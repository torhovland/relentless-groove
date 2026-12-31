import { projectListSchema, type Task } from "@relentless-groove/shared";
import { Badge } from "../components/Badge";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { Input } from "../components/Input";
import { useApiResource } from "../useApiResource";
import { oldestInbox } from "./clarify";
import type { WallClock } from "./clarify";
import { ClarifyActions } from "./ClarifyActions";
import { useClarify } from "./useClarify";

export interface ClarifyPanelProps {
  inbox: Task[];
  contextTags: string[];
  delegates: string[];
  now: WallClock;
  onChanged: () => void;
}

/** Clarifies the oldest inbox item. */
export function ClarifyPanel({
  inbox,
  contextTags,
  delegates,
  now,
  onChanged,
}: ClarifyPanelProps) {
  const task = oldestInbox(inbox);
  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );
  const clarify = useClarify({
    task,
    projectList: projects.data?.projects ?? [],
    contextTags,
    delegates,
    now,
    onChanged,
  });

  if (task === null) {
    return null;
  }

  return (
    <Card as="section" className="flex flex-col gap-4">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <h2 className="text-xl font-semibold">Clarify</h2>
        <Badge>{inbox.length} waiting</Badge>
      </div>

      <div className="flex flex-col gap-1 rounded border bg-inset p-3">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Title
          <Input
            value={clarify.title}
            disabled={clarify.busy}
            onChange={(event) => clarify.setTitle(event.target.value)}
          />
        </label>
        {task.notes && (
          <p className="text-base whitespace-pre-wrap text-muted-foreground">
            {task.notes}
          </p>
        )}
      </div>

      <ClarifyActions {...clarify.actions} />

      {clarify.error && (
        <p className="text-base text-destructive">Error: {clarify.error}</p>
      )}

      {clarify.confirmingDelete && (
        <ConfirmDialog
          title="Delete this inbox item?"
          description={`"${task.title}" will be removed for good.`}
          confirmLabel="Delete item"
          busy={clarify.busy}
          onConfirm={clarify.confirmDelete}
          onCancel={clarify.cancelDelete}
          testId="delete-clarify-item-dialog"
        />
      )}
    </Card>
  );
}
