# 0064 Server-side routine timers

## Context

The routine effort form kept a timer in local React state. Refreshing the page
or opening the app on a second device lost the start time, so a timer could not
be observed or stopped from another device. Letting the browser send elapsed
minutes on stop would also make two devices able to double-log the same run.

## Decision

Store the active timer start on the `routines` row as a nullable
`timer_started_at` timestamp. Starting is a server operation that sets the
timestamp only when it is unset, so an already-running timer is not reset.
Stopping atomically clears the timestamp only when it is set and logs the
elapsed minutes in the same transaction, computed from the server's clock and
rounded to hundredths of a minute. Clearing conditionally lets only one of two
simultaneous stops produce a log.

Clients display elapsed time from the server timestamp and refresh the routine
read in the background every five seconds while visible and on returning to the
tab. Polling avoids a new realtime transport while bounding how long another
device can show a stale timer.

## Consequences

A timer is shared across every device signed in to the account and survives a
reload. Network latency delays seeing a change on another device by at most the
poll interval, and stopping trusts the server clock rather than the device's.
The routine list and dashboard carry the extra nullable field with no change to
their existing contracts.
