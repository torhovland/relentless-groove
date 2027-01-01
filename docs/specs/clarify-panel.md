# Clarify panel

## Goal

Make the first GTD clarification step cheap: while the inbox is not empty,
Today shows the oldest captured item and every outcome for it in one panel.

## Behaviour

Below Capture, Today shows a Clarify panel whenever the inbox has at least one
item. It always works on the oldest item (`createdAt`, ascending). The item's
title is an editable field, and the chosen outcome saves the edited title: a
clarified task keeps it, and a routine or scheduled task created from it uses
it. An empty title is rejected when an outcome is chosen.

**Not actionable** offers:

- **Delete**, through the shared confirmation dialog, which removes the item.
- **Incubate**, which moves it to `someday` (Someday/Maybe).

**Actionable** offers:

- **Done it now**, which completes the item immediately.
- **Delegate**, with a name field. Any name is accepted and names already used
  by waiting-for items auto-complete. The item becomes `waiting` and stores the
  name in `delegatedTo`.
- **Calendar**, with a date and time. The time defaults to `08:00`. The item
  becomes `next` with `scheduledDate` and `scheduledTime`.
- **Routine**, with an amount of minutes, an interval and a period (day, week,
  month or year). The row reads `<minutes> minutes every <n> <period>` on one
  line without field labels, and creates a routine with that cadence and
  removes the inbox item; the routine is the commitment from then on.
- **Schedule**, with an interval and a period, directly below the routine row.
  The row reads `Once every <n> <period>` on one line without field labels and
  creates a scheduled task with that cadence, then removes the inbox item.
- **Defer**, with optional context tags. Tags are free text, so a new tag is
  created by typing it, and tags already used auto-complete. Deferred items
  become `next` with the edited title. A checkbox asks whether the outcome
  needs more than one action; when it is ticked, the edited title is used as the
  project name, matching an existing project by name or creating a new one.

## Next actions panel

After the Clarify panel, Today shows a separate Next actions panel whenever
there is work to show. It lists the work that can be done now:

1. Calendar items whose scheduled date and time have passed, longest expired
   first, with a label such as `expired 2 days ago`.
2. Routines and scheduled tasks together, most overdue or unfulfilled first,
   with a longer rolling window breaking a tie. A routine shows its remaining
   amount, a minutes field, the shared start/stop timer and a **Done it now**
   link. The timer persists on the server and is shared across devices; see
   `docs/specs/routine-timers.md`. A
   scheduled task shows `319% overdue`, or `Done 3 days ago` on its page, and a
   **Done it now** link.
3. A freshly shuffled list of the remaining next actions.

Every task line has a **Done it now** link. A routine line's link logs the
remaining amount so the cadence is fulfilled immediately; the minutes field and
timer remain for logging less than the full target. A scheduled task line
completes the task. The built-in Review line also links to the review page.
Fulfilled routines and done scheduled tasks are not next actions.

## Data and API

Tasks carry `contexts` (a string array), `delegatedTo` and `scheduledTime`
(`HH:MM`). `context` mirrors the first tag for clients that predate multiple
tags. The dashboard adds `nextActions`, `routines`, `scheduledTasks`,
`contextTags` and `delegates` for the panels. The pure ordering and expiry rules live in
`apps/web/src/clarify/clarify.ts`; the clarify panel is
`apps/web/src/clarify/ClarifyPanel.tsx` and the Next actions panel is
`apps/web/src/today/NextActionsPanel.tsx`.
