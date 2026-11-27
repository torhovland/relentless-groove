# Web API request parsing

`requestParsed` in `apps/web/src/fetchAuthed.ts` fetches JSON, validates the
body against the shared Zod schema and throws one uniform error naming the
action when the response does not match. It attaches the bearer token, retries
once with a forced refresh after a 401, sends the contract version header and
forwards `AbortSignal`. Callers never parse a response by hand.
