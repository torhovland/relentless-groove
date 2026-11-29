import type {
  Area,
  Project,
  Task,
  TaskStatus,
} from "@relentless-groove/shared";
import { useState, type ReactNode } from "react";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { Select } from "../components/Select";
import { StatusBadge } from "../components/StatusBadge";
import { formatDayMonth } from "../dateFormat";
import { taskTags } from "./taskTags";

const STATUS_OPTIONS: TaskStatus[] = [
  "inbox",
  "next",
  "waiting",
  "someday",
  "done",
];

export interface TaskCardProps {
  task: Task;
  projects: Project[];
  areas: Area[];
  onStatusChange?: ((status: TaskStatus) => void) | undefined;
  onProjectChange?: ((projectId: number | null) => void) | undefined;
  onComplete?: (() => void) | undefined;
  onDelete?: (() => void) | undefined;
  busy?: boolean | undefined;
  children?: ReactNode;
}

/** One task, with the workflow actions its list offers. */
export function TaskCard({
  task,
  projects,
  areas,
  onStatusChange,
  onProjectChange,
  onComplete,
  onDelete,
  busy = false,
  children,
}: TaskCardProps) {
  const [confirming, setConfirming] = useState(false);
  const project = projects.find((entry) => entry.id === task.projectId);
  const area = areas.find((entry) => entry.id === task.areaId);
  const due = task.dueDate ?? task.scheduledDate;

  return (
    <article className="flex flex-col gap-2 rounded-lg border bg-card p-3">
      <div className="flex flex-wrap items-start justify-between gap-2">
        <div className="min-w-0">
          <h3 className="text-base font-medium break-words">{task.title}</h3>
          {task.notes && (
            <p className="mt-1 text-base whitespace-pre-wrap text-muted-foreground">
              {task.notes}
            </p>
          )}
        </div>
        <StatusBadge status={task.status} />
      </div>

      <div className="flex flex-wrap items-center gap-2 text-sm text-muted-foreground">
        {taskTags(task).map((context) => (
          <Badge key={context} variant="outline">
            {context}
          </Badge>
        ))}
        {project && <Badge>{project.name}</Badge>}
        {area && <Badge variant="outline">{area.name}</Badge>}
        {due && (
          <Badge variant="outline">
            {formatDayMonth(due)}
            {task.scheduledTime ? ` ${task.scheduledTime}` : ""}
          </Badge>
        )}
        {task.delegatedTo && (
          <Badge variant="accent">Delegated to {task.delegatedTo}</Badge>
        )}
      </div>

      {children}

      <div className="flex flex-wrap items-end gap-2">
        {onStatusChange && (
          <label className="flex flex-col gap-1 text-sm text-muted-foreground">
            Status
            <Select
              value={task.status}
              disabled={busy}
              onChange={(event) =>
                onStatusChange(event.target.value as TaskStatus)
              }
            >
              {STATUS_OPTIONS.map((status) => (
                <option key={status} value={status}>
                  {status}
                </option>
              ))}
            </Select>
          </label>
        )}
        {onProjectChange && (
          <label className="flex flex-col gap-1 text-sm text-muted-foreground">
            Project
            <Select
              value={task.projectId ?? ""}
              disabled={busy}
              onChange={(event) =>
                onProjectChange(
                  event.target.value === "" ? null : Number(event.target.value),
                )
              }
            >
              <option value="">No project</option>
              {projects.map((entry) => (
                <option key={entry.id} value={entry.id}>
                  {entry.name}
                </option>
              ))}
            </Select>
          </label>
        )}
        <div className="ml-auto flex flex-wrap gap-2">
          {onComplete && task.status !== "done" && (
            <Button
              type="button"
              variant="primary"
              size="sm"
              disabled={busy}
              onClick={onComplete}
            >
              Complete
            </Button>
          )}
          {onDelete && (
            <Button
              type="button"
              variant="danger"
              size="sm"
              disabled={busy}
              onClick={() => setConfirming(true)}
            >
              Delete
            </Button>
          )}
        </div>
      </div>

      {confirming && onDelete && (
        <ConfirmDialog
          title="Delete this task?"
          description={`"${task.title}" will be removed for good.`}
          confirmLabel="Delete task"
          busy={busy}
          onConfirm={() => {
            setConfirming(false);
            onDelete();
          }}
          onCancel={() => setConfirming(false)}
          testId="delete-task-dialog"
        />
      )}
    </article>
  );
}
