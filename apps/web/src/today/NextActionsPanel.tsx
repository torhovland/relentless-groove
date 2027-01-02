import type { Routine, ScheduledTask, Task } from "@relentless-groove/shared";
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
import { useNavigate } from "../navigation";
import {
  cadenceLabel,
  scheduledTaskCadenceLabel,
  scheduledTaskStatusLabel,
  sortRecurringWork,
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
  scheduledTasks: ScheduledTask[];
  now: WallClock;
  busy: boolean;
  error: string | null;
  onComplete: (task: Task) => void;
  onCompleteScheduled: (task: ScheduledTask) => void;
  onLog: (routine: Routine, amount: number) => Promise<void>;
  onStartTimer?: ((routine: Routine) => Promise<void>) | undefined;
  onStopTimer?: ((routine: Routine) => Promise<void>) | undefined;
}

/**
 * Today's work list: expired calendar items first, then the routines, then a
 * fresh random sample of the remaining next actions. The panel stays hidden
 * while there is no next action to work through.
 */
export function NextActionsPanel({
  tasks,
  routines,
  scheduledTasks,
  now,
  busy,
  error,
  onComplete,
  onCompleteScheduled,
  onLog,
  onStartTimer,
  onStopTimer,
}: NextActionsPanelProps) {
  const navigate = useNavigate();
  const { expired, random } = useMemo(() => {
    const overdue = expiredCalendarTasks(tasks, now);
    const expiredIds = new Set(overdue.map((task) => task.id));
    return {
      expired: overdue,
      random: shuffled(tasks.filter((task) => !expiredIds.has(task.id))),
    };
  }, [tasks, now]);
  const recurring = useMemo(
    () =>
      sortRecurringWork([
        ...routines
          .filter((routine) => routine.active && !routine.progress.complete)
          .map((routine) => ({ kind: "routine" as const, routine })),
        ...scheduledTasks
          .filter((task) => !task.progress.completed)
          .map((scheduledTask) => ({
            kind: "scheduledTask" as const,
            scheduledTask,
          })),
      ]),
    [routines, scheduledTasks],
  );

  if (tasks.length === 0 && recurring.length === 0) {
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

      {recurring.length > 0 && (
        <div className="flex flex-col gap-2">
          <h3 className="text-base font-semibold">
            Routines and scheduled tasks
          </h3>
          <ul className="flex flex-col gap-2">
            {recurring.map((item) =>
              item.kind === "routine" ? (
                <li
                  key={`routine-${item.routine.id}`}
                  className="flex flex-col gap-2 rounded border bg-inset p-3"
                >
                  <div className="flex flex-wrap items-start justify-between gap-2">
                    <div>
                      <p className="text-base font-medium">
                        {item.routine.title}
                      </p>
                      <p className="text-sm text-muted-foreground">
                        {cadenceLabel(item.routine)} ·{" "}
                        {unfulfilledLabel(item.routine)}
                      </p>
                    </div>
                    <Badge variant="outline">
                      {item.routine.cadencePeriod}
                    </Badge>
                  </div>
                  <RoutineEffortForm
                    routine={item.routine}
                    busy={busy}
                    onLog={onLog}
                    onStartTimer={onStartTimer}
                    onStopTimer={onStopTimer}
                  />
                </li>
              ) : (
                <li
                  key={`scheduled-${item.scheduledTask.id}`}
                  className="flex flex-wrap items-start justify-between gap-2 rounded border bg-inset p-3"
                >
                  <div>
                    <p className="text-base font-medium">
                      {item.scheduledTask.title}
                    </p>
                    <p className="text-sm text-muted-foreground">
                      {scheduledTaskCadenceLabel(item.scheduledTask)} ·{" "}
                      {scheduledTaskStatusLabel(item.scheduledTask, now.date)}
                    </p>
                  </div>
                  <div className="flex flex-wrap items-center gap-2">
                    {item.scheduledTask.builtIn && (
                      <Button
                        type="button"
                        variant="link"
                        size="sm"
                        onClick={() => navigate("review")}
                      >
                        Open review
                      </Button>
                    )}
                    <Button
                      type="button"
                      variant="linkStrong"
                      size="sm"
                      disabled={busy}
                      onClick={() => onCompleteScheduled(item.scheduledTask)}
                    >
                      Done it now
                    </Button>
                  </div>
                </li>
              ),
            )}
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
