import type {
  RoutinePeriod,
  ScheduledTask,
  ScheduledTaskUpdate,
} from "@relentless-groove/shared";
import { useState } from "react";
import { Button } from "../components/Button";
import { Input } from "../components/Input";
import { Select } from "../components/Select";

const PERIODS: RoutinePeriod[] = ["day", "week", "month", "year"];

export interface ScheduledTaskEditFormProps {
  task: ScheduledTask;
  busy: boolean;
  onSave: (task: ScheduledTask, update: ScheduledTaskUpdate) => Promise<void>;
  onCancel: () => void;
}

/** Edits a scheduled task's name and cadence in place. */
export function ScheduledTaskEditForm({
  task,
  busy,
  onSave,
  onCancel,
}: ScheduledTaskEditFormProps) {
  const [title, setTitle] = useState(task.title);
  const [cadenceEvery, setCadenceEvery] = useState(String(task.cadenceEvery));
  const [cadencePeriod, setCadencePeriod] = useState<RoutinePeriod>(
    task.cadencePeriod,
  );
  const [error, setError] = useState<string | null>(null);

  async function save(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    const every = Number(cadenceEvery);
    if (title.trim() === "" || !Number.isFinite(every) || every < 1) {
      setError("Enter a name and how many periods the cadence spans.");
      return;
    }
    setError(null);
    try {
      await onSave(task, {
        title: title.trim(),
        cadenceEvery: every,
        cadencePeriod,
      });
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    }
  }

  return (
    <form
      className="grid gap-2 sm:grid-cols-2"
      onSubmit={(event) => void save(event)}
    >
      <label className="flex flex-col gap-1 text-sm text-muted-foreground sm:col-span-2">
        Scheduled task
        <Input
          value={title}
          disabled={busy}
          onChange={(event) => setTitle(event.target.value)}
        />
      </label>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Every
        <Input
          type="number"
          min="1"
          step="1"
          value={cadenceEvery}
          disabled={busy}
          onChange={(event) => setCadenceEvery(event.target.value)}
        />
      </label>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Period
        <Select
          value={cadencePeriod}
          disabled={busy}
          onChange={(event) =>
            setCadencePeriod(event.target.value as RoutinePeriod)
          }
        >
          {PERIODS.map((period) => (
            <option key={period} value={period}>
              {period}
            </option>
          ))}
        </Select>
      </label>
      <div className="flex flex-wrap items-center gap-2 self-end sm:col-span-2">
        <Button type="submit" variant="primary" size="sm" disabled={busy}>
          Save
        </Button>
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy}
          onClick={onCancel}
        >
          Cancel
        </Button>
        {error !== null && (
          <p className="text-base text-destructive">Error: {error}</p>
        )}
      </div>
    </form>
  );
}
