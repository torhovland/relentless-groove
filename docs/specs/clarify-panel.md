# Clarify panel

## Goal

Make the first GTD clarification step cheap: while the inbox is not empty,
Today shows the oldest captured item and every outcome for it in one panel.

## Behaviour

Below Capture, Today shows a Clarify panel whenever the inbox has at least one
item. It always works on the oldest item (`createdAt`, ascending).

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
  month or year). This creates a routine with that cadence and removes the
  inbox item; the routine is the commitment from then on.
- **Defer**, with optional context tags. Tags are free text, so a new tag is
  created by typing it, and tags already used auto-complete. Deferred items
  become `next`. A checkbox asks whether the outcome needs more than one
  action; when it is ticked, a project name field appears. The project name
  defaults to the inbox item's title, existing projects auto-complete, and a
  new project is created when the name does not match one.

## Next actions panel

After the Clarify panel, Today shows a separate Next actions panel whenever
there is at least one next action. It lists the work that can be done now:

1. Calendar items whose scheduled date and time have passed, longest expired
   first, with a label such as `expired 2 days ago`.
2. Routines, most unfulfilled first (the largest share of the target missing,
   with a longer rolling window breaking a tie), with the remaining amount and a
   minutes field plus a start/stop timer.
3. A freshly shuffled list of the remaining next actions.

Every task line has a **Done it now** link. A routine line never does; it logs
minutes or timer effort instead so the cadence progress advances.

## Data and API

Tasks carry `contexts` (a string array), `delegatedTo` and `scheduledTime`
(`HH:MM`). `context` mirrors the first tag for clients that predate multiple
tags. The dashboard adds `nextActions`, `routines`, `contextTags` and
`delegates` for the panels. The pure ordering and expiry rules live in
`apps/web/src/clarify/clarify.ts`; the clarify panel is
`apps/web/src/clarify/ClarifyPanel.tsx` and the Next actions panel is
`apps/web/src/today/NextActionsPanel.tsx`.
