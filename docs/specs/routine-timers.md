# Routine timers

## Goal

A routine timer belongs to the account, not to the browser tab that started it:
the user can start it on one device and see, stop and log it on another.

## Behaviour

A routine carries a nullable `timerStartedAt` timestamp. Starting a timer stores
the server's current instant in that field; starting an already-running timer
returns the routine unchanged so a stale device cannot reset the clock. The
timer control reads **Stop timer** whenever `timerStartedAt` is set, shows the
elapsed time counted from that server timestamp, and is disabled while a request
is in flight.

Stopping a timer clears `timerStartedAt` and logs the elapsed minutes in the
same server operation. The elapsed time is measured from the stored start to
the server's current instant, rounded to hundredths of a minute with the same
rule the old local timer used; a value that rounds to zero clears the timer
without adding a log. The log uses the local date sent by the stopping device,
just like a typed amount. The clear is conditional on `timerStartedAt` still
being set, so two devices stopping together produce at most one log.

The web app refreshes its routine read (the routines list and the dashboard)
in the background every five seconds while the page is visible and when the
tab becomes visible again. Another device therefore sees a remotely started
timer, its elapsed time and a remotely stopped timer without a manual reload.
The running elapsed display ticks once a second from the stored start time; it
does not need a network request per tick. Typing an amount and **Done it now**
continue to log effort directly and leave a running timer alone.

## Data and API

`Routine` gains `timerStartedAt`, an ISO timestamp or `null`. Starting is
`POST /api/routines/:id/timer/start?date=YYYY-MM-DD` and stopping is
`POST /api/routines/:id/timer/stop?date=YYYY-MM-DD`. Both return the updated
`Routine` and answer 404 when the routine does not exist or belongs to another
account. Both are idempotent: starting while running and stopping while stopped
return the current routine without logging.

The timer lives on the `routines` row as a nullable `timer_started_at` column
and the stop-time elapsed rule lives in `apps/api/src/gtd/timer.ts`. The web
form is `apps/web/src/routines/RoutineEffortForm.tsx` and the shared background
refresh option is on `apps/web/src/useApiResource.ts`. See
`docs/adrs/0064-server-side-routine-timers.md`.
