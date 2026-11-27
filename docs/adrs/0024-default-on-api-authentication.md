# ADR 0024: Authenticate every `/api` route by default

- **Status:** Accepted
- **Date:** 2026-11-08
- **Deciders:** torhovland
- **Related:** `docs/specs/auth-integration.md`, ADR 0002, ADR 0006

## Context

Authentication was opt-in per route prefix, so every new route started out
public and stayed public if its prefix was not also registered. Changing a path,
reordering registration, or mounting an alias under another prefix could
silently expose per-account data.

## Decision

- Register `requireAuth` once on `/api/*` in `createApp`, before the sub-app
  routes are mounted.
- Allow only the paths listed in `PUBLIC_API_PATHS` (`/api/health`) through
  unauthenticated. The list is exact-match: anything else under `/api`,
  including an unknown path, is rejected with 401 before routing.
- Keep `requireAdmin` as an additional middleware on `/admin/*`; it runs after
  the global `requireAuth`, which is where the identity comes from.
- Test one sample route from every protected family, the plan read and generate
  routes explicitly, and an unregistered `/api` path, so a route that moves or
  a new mount cannot become public unnoticed.

## Alternatives considered

- **Register `requireAuth` explicitly on each protected prefix.** Rejected: it
  spreads the same middleware across every factory and still allows a factory to
  forget it.
- **Keep opt-in auth and add the plan prefix only.** Rejected: it fixes this one
  route but leaves the insecure default in place for the next route.
- **Authenticate in each route factory.** Rejected: it spreads the same
  middleware across every factory and still allows a factory to forget it.

## Consequences

- A newly added `/api` route is protected without any middleware declaration.
  Making it public requires an explicit, reviewed entry in `PUBLIC_API_PATHS`.
- Unauthenticated requests to unregistered `/api` paths return 401 rather than
  404, which also avoids revealing which routes exist.
- Route-level and factory tests still mount their own `requireAuth`; they test
  a route in isolation and are unaffected.
- The public surface is one exact path, which is small enough to audit in one
  place.
