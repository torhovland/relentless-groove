import { taskSchema } from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Input } from "../components/Input";
import { SubmitButton } from "../SubmitButton";
import { requestParsed } from "../fetchAuthed";

interface CaptureFormProps {
  /** Called after the task is stored, so the list around it can reload. */
  onCaptured: () => void;
}

/** The one-line capture box: get it out of your head, into the inbox. */
export function CaptureForm({ onCaptured }: CaptureFormProps) {
  const auth = useAuth();
  const [title, setTitle] = useState("");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  async function submit(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    const trimmed = title.trim();
    if (trimmed === "" || busy) {
      return;
    }
    setBusy(true);
    setError(null);
    try {
      await requestParsed(
        "/api/tasks",
        auth,
        taskSchema,
        "Capturing the task",
        { method: "POST", json: { title: trimmed } },
      );
      setTitle("");
      onCaptured();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  return (
    <form
      className="flex flex-col gap-2"
      onSubmit={(event) => void submit(event)}
    >
      <div className="flex flex-col gap-2 sm:flex-row">
        <label className="sr-only" htmlFor="capture-title">
          What is on your mind?
        </label>
        <Input
          id="capture-title"
          value={title}
          onChange={(event) => setTitle(event.target.value)}
          placeholder="What is on your mind?"
          autoComplete="off"
          className="flex-1"
        />
        <SubmitButton
          variant="primary"
          size="lg"
          busy={busy}
          disabled={title.trim() === ""}
        >
          Capture
        </SubmitButton>
      </div>
      {error && <p className="text-base text-destructive">Error: {error}</p>}
    </form>
  );
}
