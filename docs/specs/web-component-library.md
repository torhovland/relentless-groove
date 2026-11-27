# Web component library

Primitives live in `apps/web/src/components/` and own their base look. Compose a
`variant` or `size` before `className`, and merge classes with `cn()`. A page
never repeats a primitive's base string and never builds a `className` from a
template literal; the `local/no-template-classname` rule enforces the latter.
Use an inline `style` only for a value computed at runtime, with a comment
explaining why it cannot be a utility, and never hard-code a UI colour. The
palette and font tokens live in `apps/web/src/index.css`.
