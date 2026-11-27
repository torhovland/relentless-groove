# Web token renewal

The Auth0 SDK persists the session in local storage and renews it with rotating
refresh tokens. Auth0 must allow the `refresh_token` grant and the API resource
server must allow offline access, otherwise no refresh token is issued. A 401
from the API forces one token refresh and retries the request. An unrecoverable
session error (missing refresh token, `login_required`, `consent_required`,
`invalid_grant`) drops the cached session and shows the sign-in page instead of
retrying a dead session.
