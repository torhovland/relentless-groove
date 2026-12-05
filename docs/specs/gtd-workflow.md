# GTD workflow

## Goal

Keep the five GTD workflow steps visible and cheap: capture, clarify, organise,
reflect and engage.

## Behaviour

A captured task starts with status `inbox`. Clarifying it moves it to `next`
(an actionable step), `waiting` (delegated), `someday` (parked) or `done`, or
turns it into a routine or scheduled task. Tasks may carry several context tags
(`@phone`, `@Byen`), a delegate name, a project, an area, a due date, a
scheduled date and an optional calendar time. A project is an outcome that
needs more than one action, and an area is an ongoing responsibility. The Today
page's Clarify panel owns the first pass through the inbox; see
`docs/specs/clarify-panel.md`, `docs/specs/routines.md` and
`docs/specs/scheduled-tasks.md`.

Today shows next actions whose scheduled or due date has arrived. The weekly
review reports the inbox count, active projects and the projects with no next
action. Completing a task stamps `completed_at`; moving it out of `done` clears
the stamp.

## Data and API

The wire contract is in `packages/shared/src/gtd.ts`. Areas, projects and tasks
are served by `/api/areas`, `/api/projects` and `/api/tasks`; routines and
scheduled tasks by `/api/routines` and `/api/scheduled-tasks`; the review reads
`/api/dashboard?date=YYYY-MM-DD`.
