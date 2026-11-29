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
below it. `progress.remaining` reports the missing amount. Windows span
`cadenceEvery` periods counted from `cadenceStart`, so every two weeks is a
two-week block. Periods are the calendar day, the Monday–Sunday week, the
calendar month and the calendar year, computed in UTC from the user's local
date. Inactive routines stay visible but are not reported as due. See ADR 0062.

The **Routines** page (`/routines`) lists every routine, most unfulfilled first,
with its schedule, current window and progress. Each card accepts an amount or
a start/stop timer; stopping the timer logs the elapsed minutes. The Clarify
panel reuses the same effort form for its routine list.

## Data and API

Routines are served by `/api/routines?date=YYYY-MM-DD`; effort is posted to
`/api/routines/:id/logs?date=YYYY-MM-DD` and history is read from
`/api/routines/:id/logs`. The pure progress rule lives in
`apps/api/src/gtd/serialize.ts`, the cadence window in
`packages/shared/src/date.ts`, and the page's ordering in
`apps/web/src/routines/cadence.ts`.
