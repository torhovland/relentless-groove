/**
 * True when a rejection came from an `AbortSignal` rather than a real failure.
 * A load that was cancelled because its dependency changed or its component
 * unmounted must not surface as an error.
 */
export function isAbortError(error: unknown): boolean {
  return (
    (error instanceof DOMException && error.name === "AbortError") ||
    (error instanceof Error && error.name === "AbortError")
  );
}
