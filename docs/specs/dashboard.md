# Dashboard

## Goal

Give Today and the weekly review one consistent read of the user's system.

## Behaviour

`GET /api/dashboard?date=YYYY-MM-DD` returns the inbox (oldest first), the next
actions due or scheduled on that date, waiting-for items, every next action,
active routines, active routines that are due, the list counts, the context tags
and delegate names already in use, and the active projects with no next action.
The date is the user's local calendar date, so a routine's week is judged in
their zone rather than the server's.

The Today page uses the same response for its counters, its scheduled actions,
its due routines and the Next actions panel's work list. The weekly review uses
the counters, inbox and stalled projects.
