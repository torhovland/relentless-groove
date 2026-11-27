# ADR 0059: Group web pages by feature

- **Status:** Accepted
- **Date:** 2026-11-18
- **Deciders:** torhovland

## Context

The web app had grown a flat `src/` directory: page components, their sections,
single-page helpers and tests all sat beside the app shell. It was hard to tell
which files belonged to which page and easy to add another root module.

## Decision

Every page or feature lives in its own directory under `apps/web/src/`:
`today/`, `inbox/`, `next/`, `projects/`, `routines/`, `review/`, `tasks/`,
`settings/` and `admin/`. A directory holds the page or feature component, its
sections, its single-page helpers and their tests. `tasks/` holds the task card,
capture form and full task form shared by the inbox and next-action pages.

Keep cross-page plumbing at the root: the app shell and entry point, providers
and contexts, routing, authentication, shared hooks, shared rendering helpers,
and the API, date, PWA and error utilities. `apps/web/src/rootModules.test.ts`
keeps that list explicit: adding a root module is a deliberate exception, and a
module that belongs to a feature goes in the feature's directory.

## Consequences

- A feature's code moves together and its tests sit beside it.
- The root module list is reviewable in one test and cannot grow by accident.
- Shared work is either promoted to the root deliberately or pulled into a
  feature directory; the default is the feature directory.
