# API logging

`apps/api/src/instrumentation/requestLog.ts` writes one JSON line per request
with severity, time, event, request id, method, path, status, duration and the
error on a throw. A 4xx is a warning and a 5xx an error. An incoming
`x-request-id` is reused when header-safe and echoed. Query, headers and body
are never logged, so user text stays out of the logs. See ADR 0033.
