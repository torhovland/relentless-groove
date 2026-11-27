# Test coverage

`bun run test:coverage` runs the unit suites with Bun's LCOV reporter, enforces
the per-package baselines in `scripts/coverage.ts`, and writes a merged report to
`coverage/lcov.info`. Bun only reports files a test loaded, so the baseline is a
floor on the code the suites touch. The baseline is measured with the Bun release
pinned in `.bun-version`; re-measure when the pin moves. CI publishes the table
in the job summary and attaches the report.
