# API dependency wiring

`apps/api/src/dependencies.ts` is the injectable surface. `createApp` resolves
the user, area, project, task and routine stores once and passes
`ResolvedAppDependencies` to the route factories, each of which keeps its own
production default. A field that only forwards an optional value is typed
`T | undefined` and passed through; do not conditionally spread it. Route tests
inject in-memory stores so they never need Postgres.
