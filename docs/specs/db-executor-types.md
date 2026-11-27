# Database executor types

`apps/api/src/db/index.ts` declares `DbExecutor` and `DbTransaction` once,
derived from the Drizzle client. A store that can run either accepts
`DbExecutor`; a caller inside a transaction passes the transaction handle. A
module-local copy of either type is a bug: it lets one store drift from the
shared client.
