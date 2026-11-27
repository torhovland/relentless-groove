# Authenticated user middleware

Authentication is default-on for `/api/*`. `requireAuth` verifies the bearer
token and stores the identity on the context; only the paths in
`PUBLIC_API_PATHS` (health) bypass it. `requireUser` resolves or provisions the
account on every request and stores it for handlers. `requireAdmin()` returns
403 for a member. The middleware order is version check, auth, user, then the
route. See ADR 0024 and ADR 0026.
