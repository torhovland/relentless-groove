import {
  routineLogSchema,
  routineSchema,
  scheduledTaskCompletionSchema,
  taskSchema,
  type Routine,
  type ScheduledTask,
  type Task,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { requestParsed } from "../fetchAuthed";

interface Options {
  date: string;
  onChanged: () => void;
}

/** The Next actions panel's busy state and task/routine mutations. */
export function useNextActionsWork({ date, onChanged }: Options) {
  const auth = useAuth();
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  async function perform(action: () => Promise<unknown>): Promise<void> {
    setBusy(true);
    setError(null);
    try {
      await action();
      onChanged();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  return {
    busy,
    error,
    complete: (task: Task) => {
      void perform(() =>
        requestParsed(
          `/api/tasks/${task.id}`,
          auth,
          taskSchema,
          "Completing the task",
          { method: "PATCH", json: { status: "done" } },
        ),
      );
    },
    log: (routine: Routine, amount: number) =>
      perform(() =>
        requestParsed(
          `/api/routines/${routine.id}/logs?date=${date}`,
          auth,
          routineLogSchema,
          "Logging the effort",
          { method: "POST", json: { amount } },
        ),
      ),
    startTimer: (routine: Routine) =>
      perform(() =>
        requestParsed(
          `/api/routines/${routine.id}/timer/start?date=${date}`,
          auth,
          routineSchema,
          "Starting the timer",
          { method: "POST" },
        ),
      ),
    stopTimer: (routine: Routine) =>
      perform(() =>
        requestParsed(
          `/api/routines/${routine.id}/timer/stop?date=${date}`,
          auth,
          routineSchema,
          "Stopping the timer",
          { method: "POST" },
        ),
      ),
    completeScheduled: (task: ScheduledTask) => {
      void perform(() =>
        requestParsed(
          `/api/scheduled-tasks/${task.id}/completions?date=${date}`,
          auth,
          scheduledTaskCompletionSchema,
          "Completing the scheduled task",
          { method: "POST", json: {} },
        ),
      );
    },
  };
}
