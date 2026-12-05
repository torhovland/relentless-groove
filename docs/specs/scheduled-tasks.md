# Scheduled tasks

## Goal

Model work that is done once every period, such as "water the plants once every
week", separately from a routine that accumulates effort.

## Behaviour

A scheduled task stores a title, a positive `cadenceEvery` interval and a
`cadencePeriod` (`day`, `week`, `month` or `year`). Its window is the same
rolling window as a routine's: the last `cadenceEvery` periods ending on the
measured date. Completing it records a date; it is **done** while that date is
inside the window and **due** otherwise.

Every account has one built-in **Review** scheduled task with a weekly cadence.
It is created on the first scheduled-task or dashboard read, can be renamed and
re-cadenced like any other, and cannot be deleted. The Review page links to it
and has its own **Done it now** action.

The **Scheduled tasks** page (`/scheduled-tasks`) lists every task, most overdue
first, with its window, status, **Done it now** action, and an edit form for its
name, interval and period. Non-built-in tasks can be deleted. The Clarify panel
adds a **Once** row that creates a scheduled task from the inbox item. See
`docs/adrs/0063-scheduled-tasks.md`.

## Overdue percentages

A scheduled task that is done shows `Done 3 days ago`. A task that is not done
in its window shows how overdue it is: one full window without a completion is
`100% overdue`, three weekly windows are `300% overdue`. A task that has never
been completed starts one full window overdue, so it is due immediately.

Routines use the same overdue rule when nothing has been logged in their window.
When effort has been logged but the target is not met, the routine reports the
missing share instead (`10 minutes unfulfilled (50%)`); when the target is met it
reports the fulfilled share (`112% fulfilled`). Routines and scheduled tasks are
ranked together by these percentages, so `319% overdue` outranks a `50%`
unfulfilled routine. Fulfilled routines and done scheduled tasks are never next
actions, but remain on their pages.

## Data and API

Scheduled tasks are served by `/api/scheduled-tasks?date=YYYY-MM-DD`;
completions are posted to `/api/scheduled-tasks/:id/completions?date=YYYY-MM-DD`.
The pure progress and overdue rules live in
`apps/api/src/gtd/serialize.ts` and `packages/shared/src/date.ts`, and the page's
labels and ordering live in `apps/web/src/routines/cadence.ts`.
