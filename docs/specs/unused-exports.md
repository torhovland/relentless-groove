# Unused exports

`bun run check:unused` runs Knip in production mode and fails on an export
referenced only inside its own module, a test-only export, an unused
`@relentless-groove/shared` barrel export, and an unreachable production file.
Delete dead code or wire it to a real caller. Un-export a module-local helper
rather than exporting it for a test, and rewrite the test against the production
consumer. List intentional public API in `knip.json` with a comment.
