# Error monitoring

Sentry is optional. The API initialises `@sentry/hono` only when `SENTRY_DSN` is
set; the web app initialises `@sentry/react` only when `VITE_SENTRY_DSN` is set
at build time. The web uses browser tracing and propagates trace headers to the
API origin, so a request links the two projects. The web build uploads source
maps when `SENTRY_AUTH_TOKEN`, `SENTRY_ORG` and `SENTRY_PROJECT` are set; the API
image uploads them in CI when the BuildKit secret is present. A failed upload
fails the build rather than deploying an unsymbolicated bundle.
