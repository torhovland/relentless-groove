# Web form drafts

`usePropDraft` keeps a form value derived from a server prop. The prop remains
the source of truth until the user edits it; an edit survives a re-render while
the prop still holds the value the edit was based on, and a genuinely new prop
wins. No effect copies the prop into state. See ADR 0046.
