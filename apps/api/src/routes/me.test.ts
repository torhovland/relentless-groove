import { beforeAll, describe, expect, it } from "bun:test";
import { exportJWK, generateKeyPair, SignJWT } from "jose";
import { Auth0Provider } from "../auth/auth0.js";
import { createApp } from "../index.js";
import type { StoredUser, UserStore } from "../users/store.js";
import { apiRequest } from "../testFixtures/request.js";

const ISSUER = "https://relentless-groove.eu.auth0.com/";
const AUDIENCE = "https://api.relentless-groove.hovland.co";

let validToken: string;
let app: ReturnType<typeof createApp>;
let signedInSub = "";
let timezone: string | null = null;
const deleted = { sub: null as string | null };

function storedUser(sub: string): StoredUser {
  return {
    id: 1,
    sub,
    role: "admin",
    timezone,
    createdAt: new Date(0),
  };
}

const userStore: UserStore = {
  ensureUser: (sub) => Promise.resolve(storedUser(sub)),
  getById: (id) => Promise.resolve({ ...storedUser(signedInSub), id }),
  updateSettings: (sub, settings) => {
    timezone = settings.timezone !== undefined ? settings.timezone : timezone;
    return Promise.resolve(storedUser(sub));
  },
  listUsers: () => Promise.resolve([storedUser(signedInSub)]),
  deleteUser: (sub) => {
    deleted.sub = sub;
    return Promise.resolve();
  },
};

beforeAll(async () => {
  const { publicKey, privateKey } = await generateKeyPair("RS256");
  const jwk = await exportJWK(publicKey);

  const provider = new Auth0Provider(
    { issuer: ISSUER, audience: AUDIENCE },
    () =>
      Promise.resolve(
        new Response(
          JSON.stringify({
            keys: [{ ...jwk, alg: "RS256", use: "sig", kid: "test-1" }],
          }),
          { status: 200, headers: { "content-type": "application/json" } },
        ),
      ),
  );

  app = createApp({ authProvider: provider, userStore });

  signedInSub = "auth0|person-123";
  validToken = await new SignJWT({})
    .setProtectedHeader({ alg: "RS256", kid: "test-1" })
    .setIssuer(ISSUER)
    .setAudience(AUDIENCE)
    .setSubject(signedInSub)
    .setIssuedAt()
    .setExpirationTime("1h")
    .sign(privateKey);
});

function withToken(init: RequestInit = {}): Request {
  return apiRequest("http://localhost/api/me", {
    ...init,
    headers: {
      ...init.headers,
      authorization: `Bearer ${validToken}`,
    },
  });
}

describe("GET /api/me", () => {
  it("returns 401 without an Authorization header", async () => {
    const res = await app.fetch(apiRequest("http://localhost/api/me"));
    expect(res.status).toBe(401);
  });

  it("returns 401 with a malformed bearer token", async () => {
    const res = await app.fetch(
      apiRequest("http://localhost/api/me", {
        headers: { authorization: "Bearer not-a-jwt" },
      }),
    );
    expect(res.status).toBe(401);
  });

  it("returns the identity sub and role with a valid token", async () => {
    const res = await app.fetch(withToken());
    expect(res.status).toBe(200);
    const body = (await res.json()) as {
      sub: string;
      role: string;
      timezone: string | null;
    };
    expect(body.sub).toBe(signedInSub);
    expect(body.role).toBe("admin");
    expect(body.timezone).toBeNull();
  });
});

describe("PATCH /api/me", () => {
  it("saves the user's time zone", async () => {
    const res = await app.fetch(
      withToken({
        method: "PATCH",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ timezone: "Europe/Oslo" }),
      }),
    );

    expect(res.status).toBe(200);
    const body = (await res.json()) as { timezone: string | null };
    expect(body.timezone).toBe("Europe/Oslo");
  });

  it("rejects an unknown time zone", async () => {
    const res = await app.fetch(
      withToken({
        method: "PATCH",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ timezone: "Mars/Olympus_Mons" }),
      }),
    );

    expect(res.status).toBe(400);
  });

  it("rejects an empty patch", async () => {
    const res = await app.fetch(
      withToken({
        method: "PATCH",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({}),
      }),
    );

    expect(res.status).toBe(400);
  });
});

describe("DELETE /api/me", () => {
  it("returns 401 without an Authorization header", async () => {
    const res = await app.fetch(
      apiRequest("http://localhost/api/me", { method: "DELETE" }),
    );
    expect(res.status).toBe(401);
  });

  it("deletes the signed-in account", async () => {
    const res = await app.fetch(withToken({ method: "DELETE" }));

    expect(res.status).toBe(200);
    expect(await res.json()).toEqual({ deleted: true });
    expect(deleted.sub).toBe(signedInSub);
  });
});
