# Database connection

`apps/api/src/db/connection.ts` resolves `DATABASE_URL`. Outside development and
tests an unset or blank value throws at startup, naming the variable; a deployed
process never falls back to localhost. A hosted URL that omits `sslmode` gains
`sslmode=require`. The pool bounds connection, idle and use counts, logs an idle
client's error instead of crashing, and retries one query whose connection died
before the statement was sent. The connection string is never logged.
