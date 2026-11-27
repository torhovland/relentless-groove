import { apiUrl } from "./apiUrl";
import { withApiVersion } from "./apiVersion";
import { ApiError, fetchJson } from "./fetchJson";
import type { AuthState } from "./auth";

/**
 * A request init for {@link requestParsed}. `json` is serialised into the body
 * and sent with a `content-type: application/json` header unless the caller
 * sets a content type. `body` is omitted so a call site cannot send an
 * unserialised body next to `json`.
 */
type JsonRequestInit = Omit<RequestInit, "body"> & { json?: unknown };

/**
 * Fetch JSON, attaching a bearer token when authenticated. Takes an API path
 * and resolves it against the build's origin with {@link apiUrl}. A `json`
 * value becomes the serialised request body. `init.signal` aborts the request,
 * including a token refresh that is waiting to start. A 401 can mean the cached
 * access token expired between renewals, so renew once with the provider's
 * cache bypassed and retry the request before surfacing the failure. A 426
 * means the API no longer answers this app build's contract version.
 */
async function fetchJsonAuthed<T>(
  path: string,
  auth: AuthState,
  init?: JsonRequestInit,
): Promise<T> {
  const signal = init?.signal;
  signal?.throwIfAborted();
  const token = await auth.getToken();
  signal?.throwIfAborted();
  const url = apiUrl(path);
  try {
    return await requestJson<T>(url, token, init);
  } catch (error) {
    if (!(error instanceof ApiError) || error.status !== 401) {
      throw error;
    }
    signal?.throwIfAborted();
    const refreshed = await auth.getToken({ forceRefresh: true });
    signal?.throwIfAborted();
    if (!refreshed) {
      throw error;
    }
    return requestJson<T>(url, refreshed, init);
  }
}

function requestJson<T>(
  url: string,
  token: string | undefined,
  init: JsonRequestInit | undefined,
): Promise<T> {
  const { json, ...rest } = init ?? {};
  const headers = new Headers(rest.headers);
  if (token) {
    headers.set("authorization", `Bearer ${token}`);
  }
  if (json !== undefined && !headers.has("content-type")) {
    headers.set("content-type", "application/json");
  }

  return fetchJson<T>(url, {
    ...rest,
    headers: withApiVersion(headers),
    ...(json === undefined ? {} : { body: JSON.stringify(json) }),
  });
}

/**
 * A successful response body that did not match the shared schema it was
 * validated against. Carries the schema's issues as the cause.
 */
class ResponseValidationError extends Error {
  constructor(label: string, options?: { cause?: unknown }) {
    super(`${label} returned an unexpected response`, options);
    this.name = "ResponseValidationError";
  }
}

/**
 * The schema shape `requestParsed` needs: any validator that can report a
 * typed success or a failure. A structural type keeps the web app from taking a
 * direct dependency on zod while still accepting the shared zod schemas.
 */
export interface ResponseSchema<T> {
  safeParse(
    value: unknown,
  ): { success: true; data: T } | { success: false; error: unknown };
}

/**
 * Fetch JSON with {@link fetchJsonAuthed} and validate the body against
 * `schema`. The first argument is an API path, which `fetchJsonAuthed`
 * resolves against the build's origin. It takes the same JSON request init as
 * `fetchJsonAuthed`, so a `json` value is serialised into the request body.
 */
export async function requestParsed<T>(
  path: string,
  auth: AuthState,
  schema: ResponseSchema<T>,
  label: string,
  init?: JsonRequestInit,
): Promise<T> {
  const response = await fetchJsonAuthed<unknown>(path, auth, init);
  const parsed = schema.safeParse(response);
  if (!parsed.success) {
    throw new ResponseValidationError(label, { cause: parsed.error });
  }
  return parsed.data;
}
