# Shared API boundary

`packages/shared` holds the wire contract: Zod schemas, inferred types and the
API version constants. It may import only `zod` and its own modules, never a
database driver, web framework or Node builtin, so the browser can import it
safely. API-only behaviour lives in `apps/api`. Both sides validate the same
schema: the API with `zValidator`, the web with `requestParsed`. See ADR 0055.
