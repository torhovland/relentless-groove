# ADR 0055: The shared package holds the wire contract

- **Status:** Accepted
- **Date:** 2026-11-15
- **Deciders:** torhovland

## Context

The API and the web app need the same shapes for tasks, projects, areas,
routines, routine logs and the dashboard. If each side declares its own types,
a field rename or a changed enum passes typecheck on both sides and fails at
runtime.

## Decision

`packages/shared` holds the wire contract: the Zod schemas, their inferred
types, the API error shape and the API version constants. Both sides validate
the same schema — the API through `zValidator`, the web through
`requestParsed` — so a mismatched response is a visible failure rather than a
half-rendered page.

The package may import only `zod` and its own modules. It must not import a
database driver, a web framework, a Node builtin or any API-only module, because
the browser imports it too. `packages/shared/src/dependencyGuard.test.ts`
enforces that rule.

API-only behaviour stays in `apps/api`: database stores, auth verification,
request logging, query validation and route handlers. Web-only behaviour stays
in `apps/web`.

## Consequences

- A contract change is one edit in `packages/shared`, plus any migration.
- The package is typechecked and tested on its own and is a normal Bun
  workspace dependency (`@relentless-groove/shared`).
- Anything that needs a database or a server runtime belongs in `apps/api`, not
  in the shared package.
