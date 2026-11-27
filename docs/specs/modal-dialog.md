# Modal dialogs

Every dialog mounts `Modal` (`apps/web/src/components/Modal.tsx`) while it is
open. It moves focus in, wraps Tab and Shift+Tab, closes on Escape or the
backdrop, and restores focus to the trigger. Destructive confirmations build on
`ConfirmDialog`, which puts Cancel first and disables both actions while the
operation runs. The `no-restricted-syntax` lint rule refuses a native `confirm`
so the primitive cannot be bypassed.
