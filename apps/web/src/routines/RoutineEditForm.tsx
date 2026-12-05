import type {
  Routine,
  RoutinePeriod,
  RoutineUpdate,
} from "@relentless-groove/shared";
import { useState } from "react";
import { Button } from "../components/Button";
import { Input } from "../components/Input";
import { Select } from "../components/Select";

const PERIODS: RoutinePeriod[] = ["day", "week", "month", "year"];

export interface RoutineEditFormProps {
  routine: Routine;
  busy: boolean;
  onSave: (routine: Routine, update: RoutineUpdate) => Promise<void>;
  onCancel: () => void;
}

/** Edits a routine's name, amount and cadence in place. */
export function RoutineEditForm({
  routine,
  busy,
  onSave,
  onCancel,
}: RoutineEditFormProps) {
  const [title, setTitle] = useState(routine.title);
  const [cadenceAmount, setCadenceAmount] = useState(
    String(routine.cadenceAmount),
  );
  const [cadenceEvery, setCadenceEvery] = useState(
    String(routine.cadenceEvery),
  );
  const [cadencePeriod, setCadencePeriod] = useState<RoutinePeriod>(
    routine.cadencePeriod,
  );
  const [error, setError] = useState<string | null>(null);

  async function save(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    const amount = Number(cadenceAmount);
    const every = Number(cadenceEvery);
    if (title.trim() === "" || !Number.isFinite(amount) || amount <= 0) {
      setError("Enter a name and a positive amount.");
      return;
    }
    if (!Number.isFinite(every) || every < 1) {
      setError("Enter how many periods the cadence spans.");
      return;
    }
    setError(null);
    try {
      await onSave(routine, {
        title: title.trim(),
        cadenceAmount: amount,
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
        Routine
        <Input
          value={title}
          disabled={busy}
          onChange={(event) => setTitle(event.target.value)}
        />
      </label>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Amount each period
        <Input
          type="number"
          min="0"
          step="any"
          value={cadenceAmount}
          disabled={busy}
          onChange={(event) => setCadenceAmount(event.target.value)}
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
      <div className="flex flex-wrap items-center gap-2 self-end">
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
