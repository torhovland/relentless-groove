# Web interaction tests

Component tests render with `@testing-library/react` into a real DOM provided by
`happy-dom`; `apps/web/bunfig.toml` preloads `apps/web/src/testSetup.ts` before
any test module. Prefer a user-visible query and a real interaction over a
snapshot. A test that needs an authenticated request mocks the auth module at the
process boundary and restores it afterwards.
