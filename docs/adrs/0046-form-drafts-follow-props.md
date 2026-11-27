# ADR 0046: Form drafts follow their props

- **Status:** Accepted
- **Date:** 2026-10-30
- **Deciders:** torhovland

## Context

A form whose initial value comes from a server response needs to show the
server value, keep the user's edit while the response is unchanged, and accept a
genuinely new server value. Copying the prop into state in an effect either
overwrites an edit or loops, and deriving the value on every render needs
identity-stable comparisons.

## Decision

`usePropDraft(source, isEqual)` keeps an edit together with the source it was
based on. The visible value is the edit while `isEqual(edit.base, source)` still
holds, otherwise the source. `update(next)` records the edit against the current
source. No effect copies the prop into state.

Use it for a form that saves one field at a time, such as the time-zone select
on the Settings page. A plain controlled input whose value is local state is
still the right choice when there is no server-derived initial value.

## Consequences

- A parent re-render with an equal value neither discards the draft nor adds a
  render.
- A new server value wins, so a save from another tab or a reload is visible.
- The caller supplies the equality function, because object props such as a
  time-zone setting compare by value, not identity.
