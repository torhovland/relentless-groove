# 0062 Routine cadence windows

## Context

Routines originally meant "this much every day, week or month". The clarify
flow also needs "every n days/weeks/months/years", and the routine views need
one answer for how unfulfilled the current window is.

## Decision

A routine stores `cadenceEvery` (a positive integer, default 1) and
`cadenceStart` (the date its windows are anchored to). A window spans
`cadenceEvery` period units counted from the period containing `cadenceStart`.
The period units are day, Monday–Sunday week, calendar month and calendar year.
`cadenceRange` computes the window, and `progress.remaining` reports the missing
amount so every list sorts by the same number.

`cadenceStart` is set when a routine is created and is not edited through the
ordinary cadence form. Existing rows start at `1970-01-01`, which keeps their
single-period windows aligned with the calendar.

## Consequences

Every view can sort "most unfulfilled first" from the wire contract without a
second query. Changing a routine's interval starts a new rhythm at the original
anchor; moving the anchor is a separate concern that has not been needed yet.
