# Admin settings

The only administrator is the account whose auth subject matches
`ADMIN_AUTH_SUBJECT`; there is no implicit first user and no role editing in the
app. `requireAdmin()` protects `/api/admin/*`, and `GET /api/admin/users` lists
the accounts for the admin page. A member who opens `/admin` is redirected to
Today. See ADR 0006.
