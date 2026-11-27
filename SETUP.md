# Setup checklist

The code and the GitHub repository are ready. What remains is creating the new
accounts and wiring their credentials into the repository. The long-form
reference is in [`README.md`](./README.md#deployment-runbook-one-time-setup).

## What only you can do

These steps need an interactive login or an account dashboard, so run them in
your terminal or browser. Once they are done, the rest can be finished here.

### 1. Google Cloud

```sh
gcloud auth login
gcloud auth list
```

Also note the **billing account id** (`gcloud billing accounts list`); Cloud Run
needs it linked to the new project.

### 2. Neon

```sh
neon auth
```

### 3. Cloudflare

```sh
bunx wrangler login
```

Create a **Pages:Edit API token** and note the **account id** in the Cloudflare
dashboard. The token is the one the GitHub deploy uses; the `wrangler login`
session only lets us create the Pages project locally.

### 4. Auth0

Create a new tenant for Relentless Groove (if your Auth0 plan will not create a
second tenant, we can use a new application and API in the existing tenant
instead), then a **Machine-to-Machine** application with the Auth0 Management API
scopes listed in [`.env.auth0.local.example`](./.env.auth0.local.example). Put
its domain, client id and client secret in `.env.auth0.local`:

```sh
cp .env.auth0.local.example .env.auth0.local
# edit .env.auth0.local
```

`scripts/setup-auth0.ts` then creates the SPA application, the API resource
server and the grant. Google and Apple social connections are enabled in the
Auth0 dashboard (the Management API this script can use has no connections
tools).

### 5. Sentry (optional)

Create `relentless-groove-api` and `relentless-groove-web`, plus an
organization token with source-map upload permission. Leave the DSNs empty to
run without Sentry.

## What can be finished here

After the logins and the Auth0 tenant exist, tell me to continue. I can:

- create the GCP project, billing link, Artifact Registry, deploy service
  account and Workload Identity provider;
- create the Neon project and production branch, then run the migrations;
- create the Cloudflare Pages project;
- create the Auth0 SPA, API and grant with
  `scripts/setup-auth0.ts`;
- set the repository variables and secrets;
- push a commit and watch the deploy through to the live site.

## GitHub variables and secrets

These are the values the pipeline reads. Set them with `gh variable set` /
`gh secret set`, or in the repository settings.

| Name                             | Kind   | Where it comes from                                                                             |
| -------------------------------- | ------ | ----------------------------------------------------------------------------------------------- |
| `GCP_PROJECT`                    | var    | new project id (for example `relentless-groove`)                                                |
| `ARTIFACT_REGISTRY`              | var    | `us-central1-docker.pkg.dev/<project>/relentless-groove`                                        |
| `GCP_WORKLOAD_IDENTITY_PROVIDER` | secret | `projects/<project-number>/locations/global/workloadIdentityPools/github-pool/providers/github` |
| `GCP_SERVICE_ACCOUNT`            | secret | `github-actions-deploy@<project>.iam.gserviceaccount.com`                                       |
| `CLOUDFLARE_API_TOKEN`           | secret | Pages:Edit token                                                                                |
| `CLOUDFLARE_ACCOUNT_ID`          | secret | Cloudflare account id                                                                           |
| `CF_PAGES_PROD`                  | var    | `relentless-groove-web` (already set)                                                           |
| `PROD_DATABASE_URL`              | secret | Neon pooled URL                                                                                 |
| `PROD_DATABASE_URL_UNPOOLED`     | secret | Neon direct URL                                                                                 |
| `PROD_SENTRY_DSN`                | secret | API DSN, or empty                                                                               |
| `PROD_VITE_SENTRY_DSN`           | secret | Web DSN, or empty                                                                               |
| `SENTRY_AUTH_TOKEN`              | secret | Sentry org token, or empty                                                                      |
| `SENTRY_ORG`                     | var    | Sentry org slug                                                                                 |
| `PROD_ADMIN_AUTH_SUBJECT`        | secret | Auth0 subject of the admin (optional)                                                           |
| `AUTH0_DOMAIN`                   | var    | new tenant domain                                                                               |
| `AUTH0_CLIENT_ID`                | var    | SPA client id                                                                                   |
| `AUTH0_AUDIENCE`                 | var    | `https://api.relentless-groove.hovland.co` (already set)                                        |
| `AUTH0_ISSUER`                   | var    | tenant domain plus a trailing slash                                                             |

## Go live

Once `GCP_PROJECT` and the other values are set, a push to `main` (or a manual
run of the `deploy` workflow) builds the API image, migrates Neon, deploys the
API to Cloud Run, builds the web with the Cloud Run URL and publishes it to
Cloudflare Pages. Add the custom domain `relentless-groove.hovland.co` to the
Pages project and point its DNS record at `relentless-groove-web.pages.dev`.

The first deploy also needs one of the CI runs on `main` to have succeeded; the
pipeline refuses to deploy a commit CI has not verified.
