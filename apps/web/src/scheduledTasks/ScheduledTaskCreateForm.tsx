import {
  scheduledTaskSchema,
  type RoutinePeriod,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { Input } from "../components/Input";
import { Select } from "../components/Select";
import { requestParsed } from "../fetchAuthed";

const PERIODS: RoutinePeriod[] = ["day", "week", "month", "year"];

interface ScheduledTaskCreateFormProps {
  today: string;
  onCreated: () => void;
}

/** The new scheduled task form, kept out of the page's list rendering. */
export function ScheduledTaskCreateForm({
  today,
  onCreated,
}: ScheduledTaskCreateFormProps) {
  const auth = useAuth();
  const [title, setTitle] = useState("");
  const [cadenceEvery, setCadenceEvery] = useState("1");
  const [cadencePeriod, setCadencePeriod] = useState<RoutinePeriod>("week");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  async function createScheduledTask(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    const every = Number(cadenceEvery);
    if (title.trim() === "" || !Number.isFinite(every) || every < 1) {
      return;
    }
    setBusy(true);
    setError(null);
    try {
      await requestParsed(
        `/api/scheduled-tasks?date=${today}`,
        auth,
        scheduledTaskSchema,
        "Creating the scheduled task",
        {
          method: "POST",
          json: {
            title: title.trim(),
            cadenceEvery: every,
            cadencePeriod,
          },
        },
      );
      setTitle("");
      onCreated();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  return (
    <Card as="section" className="flex flex-col gap-3">
      <h2 className="text-xl font-semibold">New scheduled task</h2>
      <form
        className="grid gap-3 sm:grid-cols-3"
        onSubmit={(event) => void createScheduledTask(event)}
      >
        <label className="flex flex-col gap-1 text-sm text-muted-foreground sm:col-span-3">
          Scheduled task
          <Input
            value={title}
            onChange={(event) => setTitle(event.target.value)}
            placeholder="Water the plants"
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Every
          <Input
            type="number"
            min="1"
            step="1"
            value={cadenceEvery}
            onChange={(event) => setCadenceEvery(event.target.value)}
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Period
          <Select
            value={cadencePeriod}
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
          <Button
            type="submit"
            variant="primary"
            size="lg"
            disabled={busy || title.trim() === ""}
          >
            {busy ? "Saving…" : "Create scheduled task"}
          </Button>
          {error && (
            <p className="text-base text-destructive">Error: {error}</p>
          )}
        </div>
      </form>
    </Card>
  );
}
