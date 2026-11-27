# ADR 0006: Admin roles

- **Status:** Accepted
- **Date:** 2026-10-21
- **Deciders:** torhovland

## Context

Accounts are created in Auth0, which is the identity provider; the API only
learns about a user when they first present a valid access token. Authorisation
must therefore be owned by our database rather than inferred from a token claim
or an environment allowlist of every account, so it keeps working if the
provider changes (ADR 0002).

The admin role is powerful: it can list every account. Provisioning must not
hand the role to whoever happens to be first, because an admin deleting their
account would silently grant access to a stranger.

## Decision

- **Accounts live in a `users` table.** Each row is keyed by the auth provider's
  subject (`auth_subject`, unique) and carries an application role (`admin` or
  `member`, constrained by a check). The role is never read from a token.
- **Provision on first authenticated request.** `UserStore.ensureUser(sub)`
  inserts the account if it is missing. It runs once per request in
  `requireUser`.
- **The admin is provisioned explicitly.** `ADMIN_AUTH_SUBJECT` names the one
  auth subject that may administer the environment. A new account with that
  subject is an `admin`; every other account is a `member`. An existing member
  is promoted only when its subject matches the configured value. With no value
  configured, every account is a member.
- **No implicit promotion.** Provisioning never promotes the earliest account or
  any account just because no admin exists. Provisioning runs in a transaction
  under a PostgreSQL advisory lock, so two concurrent first sign-ins cannot both
  insert the same account.
- **Enforce roles in the API.** `requireAdmin()` runs after `requireUser` and
  returns `403` for members; a failure to resolve the account earlier is a `503`.
  All routes under `/api/admin/*` use it.
- **Admin page.** The web app shows the admin page only when `/api/me` reports
  `role: "admin"` and lists the accounts through `GET /api/admin/users`. Hiding
  the page is convenience; the API is the enforcement point.

## Consequences

- Authorisation is explicit and testable; no token configuration is required in
  Auth0.
- The environment has no admin until an operator sets `ADMIN_AUTH_SUBJECT` and
  that subject signs in.
- There is no UI to invite, demote or promote other admins; those are direct
  database changes for now.
