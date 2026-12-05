# 0063 Scheduled tasks

## Context

A routine accumulates effort towards a target each period, such as "100 minutes
every week". Some work instead happens once per period, such as the review or
watering the plants. Modelling it as a routine with a one-unit target would
expose an effort form that does not fit, and a completed one-off task could not
be distinguished from a logged minute.

## Decision

Scheduled tasks are their own table and are completed by recording a date. Their
window is the same rolling `cadenceEvery`-period window as a routine's. A task
with a completion in the window is done; otherwise it is overdue. The overdue
percentage is the time since the last completion (or since the task was created
when it was never completed) divided by the window length, so three weekly
windows are 300%.

Every account gets one built-in review scheduled task, keyed by a `built_in`
boolean behind a partial unique index. It is created lazily on the first read,
can be edited like any other task, and is refused by the delete route.

Routines use the same overdue percentage when their window has no activity. When
they do have activity but miss the target they report the missing share instead.
Both kinds share one ranking, so the percentage is directly comparable.

## Consequences

The Review page and Today's next actions can treat the review like every other
scheduled task while still linking to the review itself. A separate completion
table keeps the built-in task's history and lets it move forward by one period
without changing the task row.
