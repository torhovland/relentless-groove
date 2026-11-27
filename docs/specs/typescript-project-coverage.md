# TypeScript project coverage

Every TypeScript file belongs to a named project: each workspace has its
`tsconfig.json`, and `tsconfig.scripts.json` owns `scripts/`. `bun run typecheck`
runs the root script project first and then each workspace. A guard test fails
when a source file sits in no project. See ADR 0054.
