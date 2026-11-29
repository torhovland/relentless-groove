import { useId } from "react";
import { Input } from "../components/Input";

export interface TagInputProps {
  id?: string;
  value: string;
  onChange: (value: string) => void;
  /** Existing tags the browser may offer as completions. */
  suggestions: string[];
  placeholder?: string;
  ariaLabel?: string;
}

/** Splits a comma-separated tag field into unique, trimmed tags. */
export function parseTags(value: string): string[] {
  return [
    ...new Set(
      value
        .split(",")
        .map((tag) => tag.trim())
        .filter((tag) => tag.length > 0),
    ),
  ];
}

/**
 * A free-form context tag field. Tags are comma separated, so a new tag is
 * created simply by typing it, and `datalist` offers the tags already in use.
 */
export function TagInput({
  id,
  value,
  onChange,
  suggestions,
  placeholder = "@home, @phone",
  ariaLabel = "Context tags",
}: TagInputProps) {
  const listId = useId();
  return (
    <>
      <Input
        id={id}
        list={listId}
        value={value}
        onChange={(event) => onChange(event.target.value)}
        placeholder={placeholder}
        aria-label={ariaLabel}
        autoComplete="off"
      />
      <datalist id={listId}>
        {suggestions.map((tag) => (
          <option key={tag} value={tag} />
        ))}
      </datalist>
    </>
  );
}
