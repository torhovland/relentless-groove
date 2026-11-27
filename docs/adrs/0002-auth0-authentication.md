# ADR 0002: Authentication — Auth0 with social connections

- **Status:** Accepted
- **Date:** 2026-10-13
- **Deciders:** torhovland

## Context

The app needs sign-in without owning password storage, account recovery or
social OAuth. It also needs an API that can verify a bearer token without
sharing a session with the browser.

## Decision

- **Adopt Auth0** as the authentication provider, on the free plan.
- Configure **Google** and **Apple** as the standard social connections. More
  connections can be added later in the dashboard.
- Use an **Auth0 SPA application** for the web app, with the authorization-code
  flow, PKCE, rotating refresh tokens and a 30-day refresh-token lifetime.
- Use an **Auth0 API resource server** with the identifier
  `https://api.relentless-groove.hovland.co` and the `read:profile` scope.
  **Allow Offline Access** must be on, or Auth0 issues no refresh token.
- Keep Auth0 behind a **provider-agnostic interface** in the API
  (`apps/api/src/auth/provider.ts`), so a later move to self-hosted auth changes
  one adapter.
- The API verifies RS256 access tokens against the tenant's JWKS with `jose`,
  checking issuer, audience and expiry. A token failure is a 401; a JWKS or
  configuration failure is a 503.

The SPA and API configuration is created by `scripts/setup-auth0.ts`, which uses
the Management API through a machine-to-machine application. Connections are
configured in the Auth0 dashboard.

## Consequences

- Sign-in, account recovery and social providers stay managed.
- The browser only holds an access token and refresh token; the API holds no
  session state.
- `AUTH0_DOMAIN`, `AUTH0_CLIENT_ID`, `AUTH0_AUDIENCE` and `AUTH0_ISSUER` are
  build/runtime configuration, documented in `.env.example` and the README.
