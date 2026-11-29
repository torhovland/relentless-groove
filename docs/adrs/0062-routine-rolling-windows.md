# 0062 Routine rolling windows

## Context

Routines originally meant "this much every day, week or month". The clarify
flow also needs "every n days/weeks/months/years", and each routine view needs
one answer for how unfulfilled the current window is. Calendar-aligned windows
would make a yearly routine reset on 1 January, so effort from last December
would disappear even though less than a year has passed.

## Decision

A routine's window is rolling: it ends on the measured date and covers the last
`cadenceEvery` periods, inclusive. A yearly routine therefore looks back one
year from today, a weekly routine looks back seven days, and so on. The period
units are day, week, month and year; `cadenceRange` computes the window in UTC.

`progress.remaining` reports the missing amount. Views rank by the share of the
target still missing (`remaining / target`), so routines with different units
compare directly. An equal share ranks the longer window first, because the same
fraction over a year is less fulfilled than over a week.

## Consequences

Effort ages out of a routine's window continuously instead of at a calendar
boundary. A routine's interval changes the length of its rolling window without
needing a separate anchor date, and no stored anchor can drift from the
measured date.
