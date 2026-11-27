# Accessibility lint

The web app runs `eslint-plugin-jsx-a11y` in recommended mode, so a missing
label, an image without alternative text, a click handler on a non-interactive
element or a positive tab index fails `bun run lint`. Primitives that render a
native control forward their props, and the plugin is configured to treat
`Input`, `Select` and `Textarea` as the element they render. Hooks are checked
by `react-hooks/rules-of-hooks` and `react-hooks/exhaustive-deps`.
