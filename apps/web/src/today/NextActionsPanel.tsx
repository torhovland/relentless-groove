import type { Routine, Task } from "@relentless-groove/shared";
import { useMemo } from "react";
import {
  expiredCalendarTasks,
  expiredLabel,
  shuffled,
} from "../clarify/clarify";
import type { WallClock } from "../clarify/clarify";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import {
  cadenceLabel,
  sortByUnfulfilled,
  unfulfilledLabel,
} from "../routines/cadence";
import { RoutineEffortForm } from "../routines/RoutineEffortForm";
import { taskTags } from "../tasks/taskTags";

interface TaskLineProps {
  task: Task;
  busy: boolean;
  onComplete: (task: Task) => void;
  suffix?: string;
}

function TaskLine({ task, busy, onComplete, suffix }: TaskLineProps) {
  return (
    <li className="flex flex-wrap items-center justify-between gap-2 rounded border bg-inset p-2">
      <div className="min-w-0">
        <p className="text-base font-medium break-words">{task.title}</p>
        <div className="flex flex-wrap items-center gap-2">
          {taskTags(task).map((context) => (
            <Badge key={context} variant="outline">
              {context}
            </Badge>
          ))}
          {suffix !== undefined && (
            <span className="text-sm text-muted-foreground">{suffix}</span>
          )}
        </div>
      </div>
      <Button
        type="button"
        variant="linkStrong"
        size="sm"
        disabled={busy}
        onClick={() => onComplete(task)}
      >
        Done it now
      </Button>
    </li>
  );
}

export interface NextActionsPanelProps {
  tasks: Task[];
  routines: Routine[];
  now: WallClock;
  busy: boolean;
  error: string | null;
  onComplete: (task: Task) => void;
  onLog: (routine: Routine, amount: number) => Promise<void>;
}

/**
 * Today's work list: expired calendar items first, then the routines, then a
 * fresh random sample of the remaining next actions. The panel stays hidden
 * while there is no next action to work through.
 */
export function NextActionsPanel({
  tasks,
  routines,
  now,
  busy,
  error,
  onComplete,
  onLog,
}: NextActionsPanelProps) {
  const { expired, random } = useMemo(() => {
    const overdue = expiredCalendarTasks(tasks, now);
    const expiredIds = new Set(overdue.map((task) => task.id));
    return {
      expired: overdue,
      random: shuffled(tasks.filter((task) => !expiredIds.has(task.id))),
    };
  }, [tasks, now]);
  const routineList = useMemo(() => sortByUnfulfilled(routines), [routines]);

  if (tasks.length === 0) {
    return null;
  }

  return (
    <Card as="section" className="flex flex-col gap-3">
      <h2 className="text-xl font-semibold">Next actions</h2>

      {error !== null && (
        <p className="text-base text-destructive">Error: {error}</p>
      )}

      {expired.length > 0 && (
        <div className="flex flex-col gap-2">
          <h3 className="text-base font-semibold text-destructive">
            Expired from the calendar
          </h3>
          <ul className="flex flex-col gap-2">
            {expired.map((task) => (
              <TaskLine
                key={task.id}
                task={task}
                busy={busy}
                onComplete={onComplete}
                suffix={expiredLabel(task, now)}
              />
            ))}
          </ul>
        </div>
      )}

      {routineList.length > 0 && (
        <div className="flex flex-col gap-2">
          <h3 className="text-base font-semibold">Routines</h3>
          <ul className="flex flex-col gap-2">
            {routineList.map((routine) => (
              <li
                key={routine.id}
                className="flex flex-col gap-2 rounded border bg-inset p-3"
              >
                <div className="flex flex-wrap items-start justify-between gap-2">
                  <div>
                    <p className="text-base font-medium">{routine.title}</p>
                    <p className="text-sm text-muted-foreground">
                      {cadenceLabel(routine)} · {unfulfilledLabel(routine)}
                    </p>
                  </div>
                  <Badge variant="outline">{routine.cadencePeriod}</Badge>
                </div>
                <RoutineEffortForm
                  routine={routine}
                  busy={busy}
                  onLog={onLog}
                />
              </li>
            ))}
          </ul>
        </div>
      )}

      {random.length > 0 && (
        <ul className="flex flex-col gap-2">
          {random.map((task) => (
            <TaskLine
              key={task.id}
              task={task}
              busy={busy}
              onComplete={onComplete}
            />
          ))}
        </ul>
      )}
    </Card>
  );
}
