# AGENTS.md

This is the working guide for an AI coding agent: the rules you must follow, the
stack and layout you work in, and the commands to run. Feature detail lives in
`docs/specs/` (indexed below); a spec is the source of truth for its behaviour.

## Project Overview

**Relentless Groove** is a Getting Things Done (GTD) app with a first-class
mechanism for **routine tasks**: work that is not finished once, but needs a
cadence such as "30 minutes every week".

- Everything is **captured** into an inbox, then **clarified** into a next
  action, a waiting-for item, a someday/maybe note, or a completed task.
- A **project** is an outcome that needs more than one action. A project without
  a next action is **stalled**, and the review surfaces it.
- An **area** is an ongoing responsibility such as Health, Work or Home.
- A **routine** carries a cadence amount, unit and period. The user logs effort
  against it, and the current period's progress decides whether it is due.
- A **scheduled task** is done once every period, such as "once every week".
  The built-in **Review** is a scheduled task that can be edited but not
  deleted.
- **Today** shows the actions scheduled or due today, plus the routines and
  scheduled tasks that still need effort this period. **Review** shows the
  inbox, stalled projects, due routines and due scheduled tasks.

The project is in active development: investigate unfamiliar files before
modifying or deleting them; they may be someone's work in progress.

## Stack

One TypeScript stack end-to-end; see `docs/adrs/` for decisions.

**Frontend.** React and TypeScript on Vite, styled with Tailwind CSS v4 and
design tokens in `apps/web/src/index.css`. Compose a primitive's `variant`/`size`
before `className`, merge classes with `cn()`, never repeat a primitive's base
string in a page, and never build a `className` from a template literal (the
`local/no-template-classname` rule fails `bun run lint`); use an inline `style`
only for a value computed at runtime, such as a progress width, with a comment
saying why it cannot be a utility, and never hard-code a UI colour. The
component library is in `apps/web/src/components/` (`Modal` owns every dialog and
`ConfirmDialog` builds every destructive confirmation on it), and each page or
feature lives in its own directory under `apps/web/src/` (`today/`, `inbox/`,
`next/`, `projects/`, `routines/`, `scheduledTasks/`, `review/`, `tasks/`,
`settings/`, `admin/`)
beside its tests; `apps/web/src/rootModules.test.ts` keeps the root to the
shared plumbing ADR 0059 lists, so a new flat module fails the unit suite. See
`docs/specs/web-component-library.md` and `docs/specs/modal-dialog.md`.

The app is an installable **PWA**; every page has a canonical URL and every
request carries the API contract version. API reads use `requestParsed` and
`useApiResource`, paths resolve through `apps/web/src/apiUrl.ts`, and form values
from the server use `usePropDraft`. Hooks and JSX are linted (`react-hooks`,
`jsx-a11y`). Stored dates render through `apps/web/src/dateFormat.ts`, which owns
the cached `Intl.DateTimeFormat` labels and parses every key in UTC so no device
zone shifts a day. See `docs/specs/pwa.md`,
`docs/specs/web-api-request-parsing.md`,
`docs/specs/web-api-resource-hook.md`,
`docs/specs/web-component-library.md` and
`docs/specs/web-date-formatting.md`.

**Backend.** TypeScript on Bun, Hono for the API, Drizzle ORM and Zod. The Bun
release is pinned once in `.bun-version`; CI's install jobs get it through
`.github/actions/setup-bun-install`, the sign-off and deploy jobs pass it to
`oven-sh/setup-bun` directly, and the API Dockerfile's `oven/bun` tags name it.
`scripts/bunVersion.test.ts` fails on a literal or floating version. Shared Zod
schemas are validated on both sides (API `zValidator`, web responses);
`packages/shared` holds the wire contract and API-only logic lives in `apps/api`.
Failures use `{ error: { code, message, details? } }` from
`packages/shared/src/apiError.ts`, and `apps/api/src/index.ts` exports the
side-effect-free `createApp` that `server.ts` runs. `DATABASE_URL` is required
outside development and tests; `apps/api/src/db/connection.ts` resolves it,
throws at startup when a deployed process omits it, logs an idle Postgres
client's error instead of crashing, and retries one query whose connection died
before the statement was sent. See `docs/specs/shared-api-boundary.md`,
`docs/specs/api-errors.md`, `docs/specs/api-server-entry.md` and
`docs/specs/database-connection.md`.

Bun workspaces: `apps/web`, `apps/api` and `packages/shared` (ADR 0055);
`scripts/` is not a workspace but is typechecked by `tsconfig.scripts.json`
(ADR 0054). PostgreSQL runs on Neon and in Docker locally
(`bun run db:generate`, `bun run db:migrate`); the API is on Cloud Run, the web
on Cloudflare Pages, and GitHub Actions deploys `main` to production
automatically (ADR 0001 and the `README.md` runbook).

**Auth.** Sign-in runs through Auth0. Roles live in `users`: only the account
whose auth subject matches `ADMIN_AUTH_SUBJECT` is admin (never implicit, none
when unset). Authentication is default-on for `/api/*`: `requireAuth` runs once
on the namespace and only `PUBLIC_API_PATHS` are public, `requireUser`
provisions the account, and `requireAdmin()` returns 403 for a member. See
`docs/specs/authenticated-user-middleware.md`, ADR 0024 and ADR 0026.

**Monitoring.** Sentry.io is optional and enabled only when its DSN is set (see
`docs/specs/error-monitoring.md`). The API and the web app are separate
projects, linked by distributed tracing.

## Commands

Run from the root; `bun run db:up` starts local PostgreSQL and `bun run dev`
runs the web app and API after migrating.

| Command                   | What it does                                            |
| ------------------------- | ------------------------------------------------------- |
| `bun run typecheck`       | TypeScript for every project and `scripts/`             |
| `bun run test`            | Unit tests, including `scripts/` and local ESLint rules |
| `bun run lint` / `format` | ESLint and Prettier (`lint:fix` / `format:fix` write)   |
| `bun run check:unused`    | Knip production export and file scan                    |
| `bun run test:coverage`   | Coverage against each package's baseline                |
| `bun run outdated`        | Report outdated dependencies                            |

## Observability and agent access

- The API writes one JSON request line to standard output with severity, time,
  event, request id, method, path, status, duration and the error on a throw; 4xx
  is a warning and 5xx an error. An incoming `x-request-id` is reused when
  header-safe and echoed; query, headers and body are never logged. See
  `docs/specs/api-logging.md`.
- The database and application logs are **accessible to the coding agent**
  through `scripts/agent.sh`. It reads the API logs and runs SQL against the
  database read-only by default; `--write` is the maintainer's explicit opt-in
  to a read-write session. Filter the JSON request lines with `jq`. See
  `docs/specs/agent-access-script.md`.

## Development Methodology

The agent does the coding, but we minimize AI "slop" and unmaintainable code
through a disciplined process:

1. **Spec before code.** For anything non-trivial, write a short spec first:
   goal, scope, acceptance criteria, and data-model/API impact; implement against
   the spec, not a vague prompt.
2. **Test-driven development.** Write failing tests, then implement to make them
   pass. New behaviour always comes with tests.
3. **Small, reviewable units of work.** One logical change per task/commit/PR;
   keep diffs small and to a single concern.
4. **Human review gate.** The agent proposes; a human verifies before merge.
5. **Static quality everywhere.** TypeScript `strict` (plus the extra flags in
   `tsconfig.base.json`), ESLint, Prettier and the unused-export scan pass in CI
   (`bun run typecheck`, `bun run lint`, `bun run format`,
   `bun run check:unused`). Every TypeScript file belongs to one named project.
   ESLint also bounds function length, complexity and positional parameters, so
   an oversized handler is split when it is written rather than after review.
   See `docs/specs/function-size-limits.md`, ADR 0061,
   `docs/specs/typescript-project-coverage.md` and ADR 0054.
6. **Full test coverage on every feature**: unit tests with `bun:test` for the
   shared contract, API logic and web components, and per-package coverage
   baselines via `bun run test:coverage` (see `docs/specs/test-coverage.md`).
7. **CI pipeline** (`.github/workflows/ci.yml`): typecheck, lint, format, unused
   exports, unit tests and coverage, the contribution sign-off check, the
   outdated-dependency check, and the `build` job (a real `vite build` plus the
   API Docker image, so a broken bundle or Dockerfile fails CI); see
   `docs/specs/ci-build-job.md`.
8. **Dependencies stay current.** CI fails the pull request when any dependency
   is outdated (`bun run outdated`), so the update is made inside the ordinary
   pull request that is open when the release appears. Update with `bun update`
   (`--latest` for a major jump), verify typecheck/lint/format/tests, and commit
   `bun.lock` (and any `package.json` change) separately.
9. **Decoupled, clearly named code.** Single-responsibility modules, explicit
   dependencies, descriptive names; don't over-abstract, but extract real
   duplication.
10. **Documents stay current.** Keep AGENTS.md accurate and write ADRs for
    significant choices. `scripts/docs.test.ts` fails on a missing referenced
    spec, ADR or source path, a duplicate ADR number, a foreign unit-test runner,
    or a spec missing from the index below.
11. **Definition of done.** Tests, types, lint and the unused-export check pass.
12. **Clean, readable code first.** Readability matters as much as working
    features; if a small feature needs many new lines, it is probably not worth
    it.
13. **Strict review.** Be strict and thorough; nitpicking is encouraged. Comment
    on the PR unless everything looks good.
14. **Implementation ends in a pull request.** Finish every implementation by
    pushing and opening a PR, not a local edit.

## Licensing

- The repository is **source-available, not open source**: PolyForm
  Noncommercial 1.0.0. Commercial use is forbidden, personal, hobby, study and
  non-commercial-organization use is allowed, and the licence is non-exclusive
  so the commercial licence, relicensing and assignment stay available. See
  `docs/adrs/0022-source-available-noncommercial-license.md`.
- Never describe the project as open source, and never add a second licence, an
  `SPDX-License-Identifier` header with other terms, or a permissive notice to
  new files. `LICENSE.md` covers every file in the repository.
- Keep the `Required Notice: Copyright (c) 2026 Tor Hovland` line intact. It is
  the attribution duty the licence enforces, and it must travel with every
  distribution.
- Contributions require the copyright assignment described in
  `CONTRIBUTING.md` before they are merged; without it the project can no
  longer be relicensed or sold.

## Working side effects

- **Verify CI before pushing.** Before pushing an implementation, run
  `bun run typecheck`, `bun run lint`, `bun run format`, `bun run check:unused`
  and `bun run test` locally (or verify the equivalent CI checks pass), and
  confirm they all succeed before pushing.
- **Make sure CI passes on PRs.** After opening or updating a PR, make sure CI
  passes.

## Development Guidelines

- Keep changes consistent with the surrounding structure, naming, style and
  patterns, and treat unfamiliar files as potential user work: investigate before
  overwriting or deleting them.
- **Never leave production exports alive only for their tests.** Delete dead
  code or wire it to a real caller. `bun run check:unused` runs Knip in production
  mode and fails on an export referenced only inside its own module, a test-only
  export, an unused `@relentless-groove/shared` barrel export, and an unreachable
  production file. See `docs/specs/unused-exports.md`.
- **Wire API dependencies through the shared context.** The injectable surface
  lives in `apps/api/src/dependencies.ts`; `createApp` resolves the stores once
  and passes `ResolvedAppDependencies` to the route factories, with their own
  `??` defaults. Do not conditionally spread a field — type it `T | undefined`
  and forward it. See `docs/specs/api-dependency-wiring.md`.
- **Forward an optional value as `T | undefined`.** When a field exists only to
  pass an optional value through, type it `T | undefined` in the consumer and
  pass the value directly instead of writing
  `...(value !== undefined ? { value } : {})`. `local/no-optional-spread` fails
  `bun run lint` on it.
- **Keep exported constants above exported functions.** Top-level
  `export const` declarations come before `export function` and
  `export default function` declarations, enforced by the
  `local/consts-before-functions` ESLint rule.

## Spec index

Every spec under `docs/specs/`, grouped by area; `scripts/docs.test.ts` fails when
a spec is missing.

**Product:** `docs/specs/gtd-workflow.md`, `docs/specs/routines.md`,
`docs/specs/routine-timers.md`, `docs/specs/scheduled-tasks.md`,
`docs/specs/clarify-panel.md`, `docs/specs/dashboard.md`.

**Web:** `docs/specs/accessibility-lint.md`, `docs/specs/modal-dialog.md`,
`docs/specs/pwa.md`, `docs/specs/web-api-base-url.md`,
`docs/specs/web-api-request-parsing.md`, `docs/specs/web-api-resource-hook.md`,
`docs/specs/web-cache-busting.md`, `docs/specs/web-component-library.md`,
`docs/specs/web-date-formatting.md`, `docs/specs/web-form-drafts.md`,
`docs/specs/web-routing.md`, `docs/specs/web-token-renewal.md`,
`docs/specs/web-interaction-tests.md`.

**API and backend:** `docs/specs/api-dependency-wiring.md`,
`docs/specs/api-errors.md`, `docs/specs/api-logging.md`,
`docs/specs/api-query-validation.md`, `docs/specs/api-server-entry.md`,
`docs/specs/api-versioning.md`, `docs/specs/auth-integration.md`,
`docs/specs/authenticated-user-middleware.md`,
`docs/specs/database-connection.md`, `docs/specs/database-indexes.md`,
`docs/specs/db-executor-types.md`, `docs/specs/shared-api-boundary.md`,
`docs/specs/unused-exports.md`.

**Tests, infrastructure and process:** `docs/specs/agent-access-script.md`,
`docs/specs/account-deletion.md`, `docs/specs/admin-settings.md`,
`docs/specs/ci-build-job.md`, `docs/specs/deploy-workflow.md`,
`docs/specs/error-monitoring.md`, `docs/specs/function-size-limits.md`,
`docs/specs/test-coverage.md`, `docs/specs/third-party-notices.md`,
`docs/specs/typescript-project-coverage.md`.
