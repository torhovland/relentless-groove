# Routines

## Goal

Model work that needs a cadence rather than a single completion, such as "30
minutes every week" or "3 sessions every week".

## Behaviour

A routine stores a positive `cadenceAmount`, a `cadenceUnit` (`minutes`, `hours`,
`sessions` or `items`), a positive `cadenceEvery` interval and a
`cadencePeriod` (`day`, `week`, `month` or `year`). The user logs effort with a
date and amount; the sum inside the current cadence window is its progress. A
routine is **complete** when the sum reaches the target and **due** while it is
below it. `progress.remaining` reports the missing amount.

Windows are **rolling**: they end on the measured date and cover the last
`cadenceEvery` periods. A yearly routine's window is the year ending today, not
the calendar year; a weekly routine's window is the seven days ending today. The
same rule applies to days and months, so effort logged a year ago falls out of a
yearly routine's window as time moves on. Periods are computed in UTC from the
user's local date. Inactive routines stay visible but are not reported as due.
See ADR 0062.

The **Routines** page (`/routines`) lists every routine, most unfulfilled first:
the share of the target still missing decides while there is activity, and an
overdue routine's percentage decides when the current window has none. An equal
share ranks the longer window first, so 15 of 30 minutes over a year is less
fulfilled than 15 of 30 minutes over a week. Each card shows its schedule,
current window and progress, and accepts an amount or a start/stop timer;
stopping the timer logs the elapsed minutes. The active timer is stored on the
server, so another device sees it and can stop it; see
`docs/specs/routine-timers.md`. The **Done it now** link logs the
remaining amount so the cadence is fulfilled immediately. A fractional minute amount is
written as whole minutes and seconds, so `20.5` reads "20 minutes 30 seconds"
rather than a floating point number. The Clarify panel reuses the same effort
form for its routine list. A routine's name, amount, interval and period can be
edited on its card.

A routine's status text follows the same rule as a scheduled task's overdue
percentage. With activity in the window and the target unmet it reads
`10 minutes unfulfilled (50%)`; when the target is met it reads
`112% fulfilled`; when nothing has been logged in the window it reads
`319% overdue`. See `docs/specs/scheduled-tasks.md`.

## Data and API

Routines are served by `/api/routines?date=YYYY-MM-DD`; effort is posted to
`/api/routines/:id/logs?date=YYYY-MM-DD` and history is read from
`/api/routines/:id/logs`. The pure progress rule lives in
`apps/api/src/gtd/serialize.ts`, the cadence window and overdue percentage in
`packages/shared/src/date.ts`, and the page's ordering in
`apps/web/src/routines/cadence.ts`.
