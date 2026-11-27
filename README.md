# Relentless Groove

A calm Getting Things Done app with a first-class mechanism for routines: work
that needs a cadence, such as "30 minutes every week".

Capture anything into the inbox, clarify it into a next action, a waiting-for
item or a someday note, keep projects moving with a visible next step, and log
effort against routines until each period's target is met. See
[`AGENTS.md`](./AGENTS.md) for the product vision, the implemented behaviour and
the development methodology.

## Licence

This project is **source-available, not open source**. It is licensed under the
[PolyForm Noncommercial License 1.0.0](./LICENSE.md): you may read it, run it,
modify it, and use it for personal, hobby, study, and non-commercial
organization purposes, but not for commercial use — including running it as a
paid service or using it inside a for-profit business. Commercial licences are
available on request.

Attribution is required. Anyone who redistributes the software or a modified
version must pass on the licence (or its URL) together with this line:

```text
Required Notice: Copyright (c) 2026 Tor Hovland
```

See [`CONTRIBUTING.md`](./CONTRIBUTING.md) for the full attribution rules and
the contribution terms. The web build emits `dist/third-party-licenses.txt` with
the notices of every package it bundles.

## Stack

- **Monorepo:** Bun workspaces
- **Web:** React + TypeScript + Vite + Tailwind CSS, installable as a PWA with
  an offline app shell
- **API:** Hono + TypeScript
- **Shared:** Zod schemas + shared types (workspace package)
- **DB:** PostgreSQL + Drizzle ORM
- **Auth:** Auth0 (SPA + access tokens verified by the API)
- **Monitoring:** Sentry (optional, enabled by DSN)

## Layout

```
apps/
  web/       React frontend (Vite)
  api/       Hono backend (Drizzle + Postgres)
packages/
  shared/    Shared Zod schemas and types
```

## Prerequisites

- [Bun](https://bun.sh), at the release pinned in
  [`.bun-version`](.bun-version)
- Docker (for the local Postgres database)

## Getting started

```sh
# Install dependencies
bun install

# Start Postgres
bun run db:up

# Apply pending migrations, then run the API and web app
bun run dev
```

`bun run dev` applies pending Drizzle migrations before starting the services.
Use `bun run db:migrate` on its own when you only want to migrate.

- Web: http://localhost:5173
- API: http://localhost:3001/api

The web dev server proxies `/api` requests to the API, so the frontend can call
`/api/...` directly.

## Environment

Copy `.env.example` to `.env` and adjust as needed. Defaults work for local
development out of the box.

Auth0 is configured through `VITE_AUTH0_*` for the browser build and
`AUTH0_ISSUER` / `AUTH0_AUDIENCE` for the API. Without it the app renders the
landing page but cannot sign in.

## Scripts

| Command                 | Description                                    |
| ----------------------- | ---------------------------------------------- |
| `bun run dev`           | Migrate, then run web + api                    |
| `bun run dev:web`       | Run web dev server only                        |
| `bun run dev:api`       | Run api dev server only                        |
| `bun run build`         | Build all packages                             |
| `bun run typecheck`     | Typecheck all packages                         |
| `bun run test`          | Run all tests                                  |
| `bun run test:coverage` | Run tests with coverage and check the baseline |
| `bun run lint`          | Run ESLint                                     |
| `bun run format`        | Check formatting                               |
| `bun run check:unused`  | Scan production files and exports with Knip    |
| `bun run db:up`         | Start Postgres (docker compose)                |
| `bun run db:down`       | Stop Postgres                                  |
| `bun run db:generate`   | Generate a Drizzle migration                   |
| `bun run db:migrate`    | Apply Drizzle migrations                       |

## PWA

The web app is installable and keeps its app shell available offline. The Vite
build generates `apps/web/dist/sw.js` from `apps/web/pwa/service-worker.js` and
precaches the complete static build. Registration is production-only, so use a
production build and preview instead of the dev server to exercise it:

```sh
bun run build
bun run --filter @relentless-groove/web preview
```

Service worker updates are offered as a reload banner; the worker never caches
`/api/*` responses.

## Database

Every account keeps its own inbox, tasks, projects, areas, routines and routine
logs. The schema is in `apps/api/src/db/schema.ts`. Migrations live in
`apps/api/drizzle`.

### Admin accounts

The administrator is provisioned explicitly. Set the API's
`ADMIN_AUTH_SUBJECT` to the Auth0 subject of the account that should administer
the environment; the account becomes an admin when it signs in, and every other
account is a member. An existing member with that subject is promoted on its
next request. No account is ever promoted implicitly: with the variable unset
the environment has no admin. Only the admin sees the admin page and can list
accounts; the API enforces the role (`403` for members). Find the subject in the
`/api/me` response after signing in once.

## Error monitoring (Sentry)

Two Sentry projects — `relentless-groove-api` and `relentless-groove-web` — keep
backend and frontend events separate, linked by distributed tracing.

Sentry is enabled only when its DSN is set; otherwise it is a no-op (local dev
and the unit-test suite). The API's Docker build uploads source maps when
`SENTRY_AUTH_TOKEN` is supplied, and the web build does the same when
`SENTRY_AUTH_TOKEN`, `SENTRY_ORG` and `SENTRY_PROJECT` are all set.

## Hosting

See [`docs/adrs/0001-hosting-cloud-run-neon-cloudflare.md`](./docs/adrs/0001-hosting-cloud-run-neon-cloudflare.md)
for the decision record.

| Concern               | Service                                                    |
| --------------------- | ---------------------------------------------------------- |
| API (Hono + Bun)      | Google Cloud Run (always-free tier, `us-central1`)         |
| Database (PostgreSQL) | Neon (free tier)                                           |
| Web (React + Vite)    | Cloudflare Pages                                           |
| CI/CD                 | GitHub Actions → production (automatic after CI on `main`) |

| Environment | Domain                         |
| ----------- | ------------------------------ |
| Production  | `relentless-groove.hovland.co` |

The API is served from its own Cloud Run URL and the web build receives that URL
as `VITE_API_URL`; the API allows the web origin through `CORS_ORIGIN`.

### Web caching

`apps/web/public/_headers` ships with every web deploy. The app shell and the
SPA fallback are served with `Cache-Control: no-cache`, so a new deploy is
picked up on the next visit, while Vite's content-hashed files under `/assets/*`
are cached for a year as `immutable`.

### Agent access

The coding agent uses `scripts/agent.sh` to read Cloud Run logs and query the
Neon database:

```sh
scripts/agent.sh logs api
scripts/agent.sh sql "SELECT * FROM users;"
scripts/agent.sh sql "DELETE FROM users WHERE id = 1;" --write
```

`logs` reads the `relentless-groove-api` service and `sql` reads
`DATABASE_URL_PROD`. The SQL session is read-only
(`default_transaction_read_only=on`); a deliberate write needs `--write`. See
[`docs/specs/agent-access-script.md`](./docs/specs/agent-access-script.md).

## Deployment runbook (one-time setup)

For the short interactive checklist, see [`SETUP.md`](./SETUP.md).

The deploy pipeline is `.github/workflows/deploy.yml`. It runs after a successful
CI run on `main` and deploys the commit CI verified; a manual dispatch may only
run from `main` on a commit with a successful CI run. Production has no
approval gate: a green `main` goes out automatically. Until the `GCP_PROJECT`
repository variable is set, the deploy jobs are skipped, so CI stays green while
the accounts are being prepared.

Configure these once.

### 1. Google Cloud

Create a project and the resources the pipeline uses. Replace `relentless-groove`
with a globally unique project id if that one is taken. The project needs a
billing account for Cloud Run; link it before enabling the services.

```sh
gcloud projects create relentless-groove --name="Relentless Groove"
gcloud billing projects link relentless-groove --billing-account=<BILLING_ACCOUNT_ID>
gcloud config set project relentless-groove
gcloud services enable run.googleapis.com artifactregistry.googleapis.com \
  iam.googleapis.com iamcredentials.googleapis.com sts.googleapis.com

gcloud artifacts repositories create relentless-groove \
  --repository-format=docker --location=us-central1

gcloud iam service-accounts create github-actions-deploy \
  --display-name="GitHub Actions deploy"

SA="github-actions-deploy@relentless-groove.iam.gserviceaccount.com"
for role in roles/run.admin roles/artifactregistry.writer roles/iam.serviceAccountUser; do
  gcloud projects add-iam-policy-binding relentless-groove \
    --member="serviceAccount:${SA}" --role="${role}"
done

gcloud iam workload-identity-pools create github-pool --location=global
gcloud iam workload-identity-pools providers create-oidc github \
  --location=global --workload-identity-pool=github-pool \
  --issuer-uri=https://token.actions.githubusercontent.com \
  --attribute-mapping=google.subject=assertion.sub,attribute.repository=assertion.repository \
  --attribute-condition="assertion.repository=='torhovland/relentless-groove'"

gcloud iam service-accounts add-iam-policy-binding "${SA}" \
  --role=roles/iam.workloadIdentityUser \
  --member="principalSet://iam.googleapis.com/projects/$(gcloud projects describe relentless-groove --format='value(projectNumber)')/locations/global/workloadIdentityPools/github-pool/attribute.repository/torhovland/relentless-groove"
```

Record the project id, project number and the WIF provider resource name
(`projects/<number>/locations/global/workloadIdentityPools/github-pool/providers/github`).

### 2. Neon

Create a Neon project and its `production` branch, then copy the two connection
strings:

- `DATABASE_URL` — pooled, used by the running API.
- `DATABASE_URL_UNPOOLED` — direct, used by migrations.

Migrations run automatically in the deploy pipeline. The API refuses to start
outside development and tests when `DATABASE_URL` is missing.

### 3. Cloudflare Pages

Create a Pages project named `relentless-groove-web` (the deploy step creates it
if it is missing). Create an API token with **Pages:Edit** and record the
account id. Add the custom domain `relentless-groove.hovland.co` to the Pages
project and point the Cloudflare DNS record at it (a proxied `CNAME` to
`relentless-groove-web.pages.dev`).

### 4. Auth0

Create a tenant, an SPA application and an API. The application needs:

- Allowed callback URLs: `http://localhost:5173` and
  `https://relentless-groove.hovland.co`
- Allowed logout URLs: the same two origins
- Allowed web origins: the same two origins
- `refresh_token` grant and refresh-token rotation
- Audience `https://api.relentless-groove.hovland.co`

The API resource server needs the identifier
`https://api.relentless-groove.hovland.co`, **Allow Offline Access** enabled,
and the `read:profile` scope granted to the SPA.

`scripts/setup-auth0.ts` can create the client, resource server and grant from a
Management API token. Set `AUTH0_DOMAIN`, `AUTH0_M2M_CLIENT_ID` and
`AUTH0_M2M_CLIENT_SECRET`, then run:

```sh
bun run scripts/setup-auth0.ts
```

The script prints the client id and warns when the social connections still have
to be enabled in the dashboard (the Management API exposes no connections
tools).

### 5. Sentry (optional)

Create `relentless-groove-api` and `relentless-groove-web` projects and an
organization auth token with source-map upload permission. Leave the DSNs empty
to run without Sentry.

### 6. GitHub repository variables and secrets

| Name                             | Kind   | Value                                                                                   |
| -------------------------------- | ------ | --------------------------------------------------------------------------------------- |
| `GCP_PROJECT`                    | var    | `relentless-groove`                                                                     |
| `ARTIFACT_REGISTRY`              | var    | `us-central1-docker.pkg.dev/relentless-groove/relentless-groove`                        |
| `GCP_WORKLOAD_IDENTITY_PROVIDER` | secret | `projects/<number>/locations/global/workloadIdentityPools/github-pool/providers/github` |
| `GCP_SERVICE_ACCOUNT`            | secret | `github-actions-deploy@relentless-groove.iam.gserviceaccount.com`                       |
| `CLOUDFLARE_API_TOKEN`           | secret | Pages:Edit token                                                                        |
| `CLOUDFLARE_ACCOUNT_ID`          | secret | Cloudflare account id                                                                   |
| `CF_PAGES_PROD`                  | var    | `relentless-groove-web`                                                                 |
| `PROD_DATABASE_URL`              | secret | Neon pooled URL                                                                         |
| `PROD_DATABASE_URL_UNPOOLED`     | secret | Neon direct URL                                                                         |
| `PROD_SENTRY_DSN`                | secret | API DSN (may be empty)                                                                  |
| `PROD_VITE_SENTRY_DSN`           | secret | Web DSN (may be empty)                                                                  |
| `SENTRY_AUTH_TOKEN`              | secret | Sentry org auth token (may be empty)                                                    |
| `SENTRY_ORG`                     | var    | Sentry org slug                                                                         |
| `PROD_ADMIN_AUTH_SUBJECT`        | secret | Auth0 subject of the admin (optional; unset means no admin)                             |
| `AUTH0_DOMAIN`                   | var    | Tenant domain, e.g. `relentless-groove.eu.auth0.com`                                    |
| `AUTH0_CLIENT_ID`                | var    | SPA client id                                                                           |
| `AUTH0_AUDIENCE`                 | var    | `https://api.relentless-groove.hovland.co`                                              |
| `AUTH0_ISSUER`                   | var    | Tenant domain plus a trailing slash                                                     |

Set the variables and secrets with `gh variable set` / `gh secret set`, or in
the repository settings.

### 7. Deploy

Push to `main` after CI passes. The pipeline:

1. Builds and pushes `relentless-groove-api` to Artifact Registry.
2. Runs the Drizzle migrations against Neon.
3. Deploys the API to Cloud Run and captures its URL.
4. Builds the web app with that URL and publishes it to Cloudflare Pages.
