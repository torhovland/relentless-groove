# Auth integration

The browser signs in with Auth0 through `@auth0/auth0-react`; the adapter in
`apps/web/src/auth/` is the only module that imports the SDK. The API verifies
RS256 access tokens against the tenant's JWKS with `jose`, checking issuer,
audience and expiry in `apps/api/src/auth/auth0.ts`. A token failure is a 401; a
JWKS or configuration failure is a 503, so an outage is not mistaken for a
signed-out user. See ADR 0002.
