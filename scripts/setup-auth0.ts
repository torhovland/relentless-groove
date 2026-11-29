#!/usr/bin/env bun
/**
 * Creates (or updates) the Auth0 SPA application, API resource server and
 * client grant Relentless Groove needs.
 *
 * This uses the Management API through a machine-to-machine application. Set:
 *   AUTH0_DOMAIN, AUTH0_M2M_CLIENT_ID, AUTH0_M2M_CLIENT_SECRET
 * and optionally AUTH0_AUDIENCE (defaults to the production API identifier).
 *
 * The M2M application needs the scopes described in `.env.auth0.local.example`.
 * Social connections (Google, Apple, …) are configured in the Auth0 dashboard;
 * the Management API this script can use exposes no connections tools.
 */

const DOMAIN = required("AUTH0_DOMAIN").replace(/\/$/, "");
const M2M_CLIENT_ID = required("AUTH0_M2M_CLIENT_ID");
const M2M_CLIENT_SECRET = required("AUTH0_M2M_CLIENT_SECRET");
const AUDIENCE =
  process.env.AUTH0_AUDIENCE ?? "https://api.relentless-groove.hovland.co";
const API_NAME = "relentless-groove-api";
const WEB_NAME = "relentless-groove-web";
const WEB_ORIGINS = [
  "http://localhost:5173",
  "https://relentless-groove.hovland.co",
  "https://relentless-groove-web.pages.dev",
];
const SCOPE = "read:profile";

interface ResourceServer {
  id: string;
  identifier: string;
}

interface Client {
  client_id: string;
  name: string;
}

const token = await managementToken();

async function managementToken(): Promise<string> {
  const response = await fetch(`https://${DOMAIN}/oauth/token`, {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify({
      client_id: M2M_CLIENT_ID,
      client_secret: M2M_CLIENT_SECRET,
      audience: `https://${DOMAIN}/api/v2/`,
      grant_type: "client_credentials",
    }),
  });
  if (!response.ok) {
    throw new Error(`Auth0 token request failed: ${await response.text()}`);
  }
  const body = (await response.json()) as { access_token?: string };
  if (!body.access_token) {
    throw new Error("Auth0 token response has no access_token");
  }
  return body.access_token;
}

async function api<T>(
  path: string,
  init: { method?: string; body?: unknown } = {},
): Promise<T> {
  const response = await fetch(`https://${DOMAIN}/api/v2${path}`, {
    method: init.method ?? "GET",
    headers: {
      authorization: `Bearer ${token}`,
      "content-type": "application/json",
    },
    ...(init.body === undefined ? {} : { body: JSON.stringify(init.body) }),
  });
  if (!response.ok) {
    throw new Error(
      `${init.method ?? "GET"} ${path} failed (${response.status}): ${await response.text()}`,
    );
  }
  return (await response.json()) as T;
}

async function ensureResourceServer(): Promise<ResourceServer> {
  const servers = await api<ResourceServer[]>("/resource-servers?per_page=100");
  const existing = servers.find((server) => server.identifier === AUDIENCE);
  const settings = {
    name: API_NAME,
    allow_offline_access: true,
    signing_alg: "RS256",
    scopes: [
      { value: SCOPE, description: "Read the signed-in user's profile" },
    ],
  };
  if (existing) {
    // Auth0 refuses to change a resource server's identifier, so the update
    // carries only the settings that may change.
    await api(`/resource-servers/${existing.id}`, {
      method: "PATCH",
      body: settings,
    });
    return existing;
  }
  return await api<ResourceServer>("/resource-servers", {
    method: "POST",
    body: { ...settings, identifier: AUDIENCE },
  });
}

async function ensureClient(): Promise<Client> {
  const clients = await api<Client[]>(
    "/clients?per_page=100&fields=client_id,name&include_fields=true",
  );
  const existing = clients.find((client) => client.name === WEB_NAME);
  const body = {
    name: WEB_NAME,
    app_type: "spa",
    oidc_conformant: true,
    grant_types: ["authorization_code", "refresh_token"],
    token_endpoint_auth_method: "none",
    callbacks: WEB_ORIGINS,
    allowed_logout_urls: WEB_ORIGINS,
    web_origins: WEB_ORIGINS,
    allowed_origins: WEB_ORIGINS,
    refresh_token: {
      rotation_type: "rotating",
      expiration_type: "expiring",
      token_lifetime: 2592000,
      idle_token_lifetime: 1296000,
      leeway: 60,
    },
  };
  if (existing) {
    await api(`/clients/${existing.client_id}`, { method: "PATCH", body });
    return existing;
  }
  return await api<Client>("/clients", { method: "POST", body });
}

async function ensureGrant(clientId: string): Promise<void> {
  try {
    await api("/client-grants", {
      method: "POST",
      body: {
        client_id: clientId,
        audience: AUDIENCE,
        scope: [SCOPE],
      },
    });
  } catch (error) {
    // A second run finds the grant already present; that is not a failure.
    if (error instanceof Error && error.message.includes("(409)")) {
      return;
    }
    throw error;
  }
}

const server = await ensureResourceServer();
const client = await ensureClient();
await ensureGrant(client.client_id);

console.log("Auth0 is configured for Relentless Groove.\n");
console.log(`AUTH0_DOMAIN=${DOMAIN}`);
console.log(`AUTH0_CLIENT_ID=${client.client_id}`);
console.log(`AUTH0_AUDIENCE=${server.identifier}`);
console.log(`AUTH0_ISSUER=https://${DOMAIN}/`);
console.log(
  "\nAdd these as repository variables, then enable the social connections in the Auth0 dashboard.",
);

function required(name: string): string {
  const value = process.env[name]?.trim();
  if (!value) {
    throw new Error(`${name} must be set`);
  }
  return value;
}

export {};
