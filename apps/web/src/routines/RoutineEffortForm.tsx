import type { Routine } from "@relentless-groove/shared";
import { useEffect, useState } from "react";
import { Button } from "../components/Button";
import { Input } from "../components/Input";

export interface RoutineEffortFormProps {
  routine: Routine;
  busy: boolean;
  onLog: (routine: Routine, amount: number) => Promise<void>;
  onStartTimer?: ((routine: Routine) => Promise<void>) | undefined;
  onStopTimer?: ((routine: Routine) => Promise<void>) | undefined;
}

function formatElapsed(milliseconds: number): string {
  const total = Math.max(0, Math.floor(milliseconds / 1000));
  const minutes = Math.floor(total / 60);
  const seconds = total % 60;
  return `${String(minutes).padStart(2, "0")}:${String(seconds).padStart(2, "0")}`;
}

/** Logs routine effort either from a typed amount or from a running timer. */
export function RoutineEffortForm({
  routine,
  busy,
  onLog,
  onStartTimer,
  onStopTimer,
}: RoutineEffortFormProps) {
  const [amount, setAmount] = useState("");
  const [localStartedAt, setLocalStartedAt] = useState<number | null>(null);
  const [now, setNow] = useState(() => Date.now());
  const parsed = Number(amount);
  const storedStartedAt =
    routine.timerStartedAt === null || routine.timerStartedAt === undefined
      ? null
      : Date.parse(routine.timerStartedAt);
  const serverStartedAt =
    storedStartedAt !== null && Number.isFinite(storedStartedAt)
      ? storedStartedAt
      : null;
  const startedAt = serverStartedAt ?? localStartedAt;

  useEffect(() => {
    if (startedAt === null) {
      return;
    }
    const tick = () => setNow(Date.now());
    tick();
    const timer = window.setInterval(tick, 1000);
    return () => window.clearInterval(timer);
  }, [startedAt]);

  const elapsed = startedAt === null ? 0 : Math.max(0, now - startedAt);

  async function logAmount(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    if (!Number.isFinite(parsed) || parsed <= 0 || busy) {
      return;
    }
    await onLog(routine, parsed);
    setAmount("");
  }

  async function toggleTimer(): Promise<void> {
    if (busy) {
      return;
    }
    if (startedAt !== null) {
      if (onStopTimer !== undefined) {
        await onStopTimer(routine);
        return;
      }
      if (localStartedAt !== null) {
        const minutes =
          Math.round(((Date.now() - localStartedAt) / 60_000) * 100) / 100;
        setLocalStartedAt(null);
        if (minutes > 0) {
          await onLog(routine, minutes);
        }
      }
      return;
    }
    if (onStartTimer !== undefined) {
      await onStartTimer(routine);
      return;
    }
    setLocalStartedAt(Date.now());
    setNow(Date.now());
  }

  async function logRemaining(): Promise<void> {
    if (busy || routine.progress.remaining <= 0) {
      return;
    }
    await onLog(routine, routine.progress.remaining);
  }

  return (
    <div className="flex flex-col gap-2">
      <form
        className="flex flex-col gap-2 sm:flex-row sm:items-end"
        onSubmit={(event) => void logAmount(event)}
      >
        <label className="flex min-w-0 flex-1 flex-col gap-1 text-sm text-muted-foreground">
          Amount in {routine.cadenceUnit}
          <Input
            type="number"
            min="0"
            step="any"
            value={amount}
            disabled={busy}
            onChange={(event) => setAmount(event.target.value)}
            placeholder="e.g. 15"
          />
        </label>
        <Button
          type="submit"
          variant="secondary"
          size="md"
          className="shrink-0 whitespace-nowrap"
          disabled={busy || !Number.isFinite(parsed) || parsed <= 0}
        >
          Log effort
        </Button>
      </form>
      <div className="flex flex-wrap items-center gap-2">
        <Button
          type="button"
          variant={startedAt === null ? "secondary" : "primary"}
          size="sm"
          className="whitespace-nowrap"
          disabled={busy}
          onClick={() => void toggleTimer()}
        >
          {startedAt === null ? "Start timer" : "Stop timer"}
        </Button>
        {startedAt !== null && (
          <span
            aria-live="off"
            className="text-sm text-muted-foreground tabular-nums"
          >
            {formatElapsed(elapsed)}
          </span>
        )}
        {routine.progress.remaining > 0 && (
          <Button
            type="button"
            variant="linkStrong"
            size="sm"
            className="ml-auto whitespace-nowrap"
            disabled={busy}
            onClick={() => void logRemaining()}
          >
            Done it now
          </Button>
        )}
      </div>
    </div>
  );
}
