# Routines

## Goal

Model work that needs a cadence rather than a single completion, such as "30
minutes every week" or "3 sessions every week".

## Behaviour

A routine stores a positive `cadenceAmount`, a `cadenceUnit` (`minutes`, `hours`,
`sessions` or `items`) and a `cadencePeriod` (`day`, `week` or `month`). The user
logs effort with a date and amount; the sum inside the current period is its
progress. A routine is **complete** when the sum reaches the target and **due**
while it is below it. Periods are the calendar day, the Monday–Sunday week and
the calendar month, computed in UTC from the user's local date. Inactive
routines stay visible but are not reported as due.

## Data and API

Routines are served by `/api/routines?date=YYYY-MM-DD`; effort is posted to
`/api/routines/:id/logs?date=YYYY-MM-DD` and history is read from
`/api/routines/:id/logs`. The pure progress rule lives in
`apps/api/src/gtd/serialize.ts`.
