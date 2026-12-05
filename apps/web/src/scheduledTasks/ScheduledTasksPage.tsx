import {
  deletedSchema,
  scheduledTaskCompletionSchema,
  scheduledTaskListSchema,
  scheduledTaskSchema,
  type ScheduledTask,
  type ScheduledTaskUpdate,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { useCurrentUser } from "../CurrentUserProvider";
import { requestParsed } from "../fetchAuthed";
import {
  scheduledTaskCadenceLabel,
  scheduledTaskStatusLabel,
  sortScheduledTasks,
} from "../routines/cadence";
import { localToday } from "../useToday";
import { useApiResource } from "../useApiResource";
import { ScheduledTaskCreateForm } from "./ScheduledTaskCreateForm";
import { ScheduledTaskEditForm } from "./ScheduledTaskEditForm";

interface ScheduledTaskCardProps {
  task: ScheduledTask;
  today: string;
  busy: boolean;
  onComplete: (task: ScheduledTask) => void;
  onUpdate: (task: ScheduledTask, update: ScheduledTaskUpdate) => Promise<void>;
  onDelete: (task: ScheduledTask) => void;
}

function ScheduledTaskCard({
  task,
  today,
  busy,
  onComplete,
  onUpdate,
  onDelete,
}: ScheduledTaskCardProps) {
  const [confirming, setConfirming] = useState(false);
  const [editing, setEditing] = useState(false);

  return (
    <article className="flex flex-col gap-3 rounded-lg border bg-card p-4">
      <div className="flex flex-wrap items-start justify-between gap-2">
        <div>
          <h3 className="text-lg font-semibold">{task.title}</h3>
          <p className="text-sm text-muted-foreground">
            {scheduledTaskCadenceLabel(task)}
          </p>
        </div>
        <div className="flex flex-wrap gap-2">
          {task.builtIn && <Badge variant="outline">Built-in</Badge>}
          <Badge variant={task.progress.completed ? "accent" : "danger"}>
            {scheduledTaskStatusLabel(task, today)}
          </Badge>
        </div>
      </div>

      <p className="text-sm text-muted-foreground">
        {task.progress.periodStart} – {task.progress.periodEnd}
      </p>

      {editing ? (
        <ScheduledTaskEditForm
          task={task}
          busy={busy}
          onSave={async (entry, update) => {
            await onUpdate(entry, update);
            setEditing(false);
          }}
          onCancel={() => setEditing(false)}
        />
      ) : (
        <div className="flex flex-wrap gap-2">
          <Button
            type="button"
            variant="primary"
            size="sm"
            disabled={busy}
            onClick={() => onComplete(task)}
          >
            Done it now
          </Button>
          <Button
            type="button"
            variant="secondary"
            size="sm"
            disabled={busy}
            onClick={() => setEditing(true)}
          >
            Edit
          </Button>
          {!task.builtIn && (
            <Button
              type="button"
              variant="danger"
              size="sm"
              className="ml-auto"
              disabled={busy}
              onClick={() => setConfirming(true)}
            >
              Delete
            </Button>
          )}
        </div>
      )}

      {confirming && (
        <ConfirmDialog
          title="Delete this scheduled task?"
          description={`"${task.title}" and its completion history will be removed for good.`}
          confirmLabel="Delete scheduled task"
          busy={busy}
          onConfirm={() => {
            setConfirming(false);
            onDelete(task);
          }}
          onCancel={() => setConfirming(false)}
          testId="delete-scheduled-task-dialog"
        />
      )}
    </article>
  );
}

/** Tasks done once every cadence, such as once every week. */
export function ScheduledTasksPage() {
  const auth = useAuth();
  const { user } = useCurrentUser();
  const today = localToday(user?.timezone);
  const [busyId, setBusyId] = useState<number | null>(null);

  const scheduledTasks = useApiResource(
    `/api/scheduled-tasks?date=${today}`,
    scheduledTaskListSchema,
    "Loading scheduled tasks",
  );

  const taskList = sortScheduledTasks(
    scheduledTasks.data?.scheduledTasks ?? [],
  );

  async function complete(task: ScheduledTask): Promise<void> {
    setBusyId(task.id);
    try {
      await requestParsed(
        `/api/scheduled-tasks/${task.id}/completions?date=${today}`,
        auth,
        scheduledTaskCompletionSchema,
        "Completing the scheduled task",
        { method: "POST", json: {} },
      );
      scheduledTasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function update(
    task: ScheduledTask,
    patch: ScheduledTaskUpdate,
  ): Promise<void> {
    setBusyId(task.id);
    try {
      await requestParsed(
        `/api/scheduled-tasks/${task.id}?date=${today}`,
        auth,
        scheduledTaskSchema,
        "Updating the scheduled task",
        { method: "PATCH", json: patch },
      );
      scheduledTasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function remove(task: ScheduledTask): Promise<void> {
    setBusyId(task.id);
    try {
      await requestParsed(
        `/api/scheduled-tasks/${task.id}`,
        auth,
        deletedSchema,
        "Deleting the scheduled task",
        { method: "DELETE" },
      );
      scheduledTasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Scheduled tasks</h1>
        <p className="text-base text-muted-foreground">
          Work that is done once every period, such as the review. Mark it done
          to reset its period.
        </p>
      </header>

      <ScheduledTaskCreateForm
        today={today}
        onCreated={scheduledTasks.reload}
      />

      {scheduledTasks.error && (
        <p className="text-base text-destructive">
          Error: {scheduledTasks.error}
        </p>
      )}

      {taskList.map((task) => (
        <ScheduledTaskCard
          key={task.id}
          task={task}
          today={today}
          busy={busyId === task.id}
          onComplete={(entry) => void complete(entry)}
          onUpdate={update}
          onDelete={(entry) => void remove(entry)}
        />
      ))}

      {taskList.length === 0 && (
        <Card as="section">
          <p className="text-base text-muted-foreground">
            No scheduled tasks yet. Add one above, for example “Water the plants
            once every week”.
          </p>
        </Card>
      )}
    </div>
  );
}
