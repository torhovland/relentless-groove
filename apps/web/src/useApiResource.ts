import {
  useCallback,
  useEffect,
  useRef,
  useState,
  type Dispatch,
  type SetStateAction,
} from "react";
import { useAppStatus } from "./AppStatus";
import { useAuth, type AuthState } from "./auth";
import { requestParsed, type ResponseSchema } from "./fetchAuthed";
import { isAbortError } from "./requestAbort";
import { reportError } from "./reportError";

/** One validated GET request a resource hook should load. */
export interface ApiRequest<T> {
  /** The API path; the request helpers add the build's base URL. */
  path: string;
  schema: ResponseSchema<T>;
  action: string;
}

/** How a loaded resource reports itself to the rest of the app. */
export interface ApiResourceOptions {
  /**
   * Register the header spinner under this source while the request is in
   * flight. Omit it for a background load with no page-level spinner.
   */
  statusSource?: string;
  /**
   * Refetch in the background this many milliseconds after the last load
   * while the page is visible, and again whenever the tab becomes visible.
   */
  pollIntervalMs?: number | undefined;
}

export interface ApiResourceState<T> {
  data: T | null;
  loading: boolean;
  error: string | null;
  /** Refetches the current request. */
  reload: () => void;
  /** Replaces the data after a mutation, for example a saved setting. */
  setData: Dispatch<SetStateAction<T | null>>;
  /** Clears a stale error after a successful mutation. */
  setError: Dispatch<SetStateAction<string | null>>;
}

/**
 * Loads one authenticated, schema-validated GET and owns its abort, loading,
 * error, reload and header-spinner state. `path` is an API path and both the
 * request and the effect key (the base URL is resolved by `requestParsed`): put
 * every input that should trigger a refetch in the path, and pass `null` while
 * there is nothing to load. A request that is aborted by a path change or an
 * unmount never reaches state and never surfaces as an error.
 */
export function useApiResource<T>(
  path: string | null,
  schema: ResponseSchema<T>,
  action: string,
  options: ApiResourceOptions = {},
): ApiResourceState<T> {
  const auth = useAuth();
  const load = useCallback(
    (signal: AbortSignal): Promise<T> => {
      if (path === null) {
        return Promise.reject(
          new Error("useApiResource cannot load without a path"),
        );
      }
      return requestParsed(path, auth, schema, action, { signal });
    },
    [auth, path, schema, action],
  );
  return useResourceState(auth, path, load, options);
}

function useResourceState<T>(
  auth: AuthState,
  key: string | null,
  load: (signal: AbortSignal) => Promise<T>,
  options: ApiResourceOptions,
): ApiResourceState<T> {
  const { statusSource, pollIntervalMs } = options;
  const { setStatus } = useAppStatus();
  const [data, setData] = useState<T | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  const [reloadKey, setReloadKey] = useState(0);
  const loadRef = useRef(load);

  useEffect(() => {
    loadRef.current = load;
  }, [load]);

  useEffect(() => {
    if (statusSource === undefined) {
      return;
    }
    setStatus(statusSource, loading ? "loading" : null);
    return () => setStatus(statusSource, null);
  }, [loading, setStatus, statusSource]);

  useEffect(() => {
    if (key === null || !auth.isAuthenticated) {
      setLoading(false);
      return;
    }
    const controller = new AbortController();
    setLoading(true);
    setError(null);
    void loadRef
      .current(controller.signal)
      .then((next) => {
        if (!controller.signal.aborted) {
          setData(next);
        }
      })
      .catch((err: unknown) => {
        if (!controller.signal.aborted && !isAbortError(err)) {
          setError(reportError(err));
        }
      })
      .finally(() => {
        if (!controller.signal.aborted) {
          setLoading(false);
        }
      });
    return () => controller.abort();
  }, [auth, key, reloadKey]);

  useEffect(() => {
    if (key === null || !auth.isAuthenticated || pollIntervalMs === undefined) {
      return;
    }
    const refresh = () => {
      if (document.visibilityState === "visible") {
        setReloadKey((value) => value + 1);
      }
    };
    const interval = window.setInterval(refresh, pollIntervalMs);
    document.addEventListener("visibilitychange", refresh);
    return () => {
      window.clearInterval(interval);
      document.removeEventListener("visibilitychange", refresh);
    };
  }, [auth, key, pollIntervalMs]);

  const reload = useCallback(() => {
    setReloadKey((value) => value + 1);
  }, []);

  return { data, loading, error, reload, setData, setError };
}
