import {
  dashboardSchema,
  scheduledTaskCompletionSchema,
  type ScheduledTask,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { useCurrentUser } from "../CurrentUserProvider";
import { requestParsed } from "../fetchAuthed";
import { useNavigate } from "../navigation";
import {
  scheduledTaskCadenceLabel,
  scheduledTaskStatusLabel,
  unfulfilledLabel,
} from "../routines/cadence";
import { localToday } from "../useToday";
import { useApiResource } from "../useApiResource";

interface ReviewHeaderProps {
  reviewTask: ScheduledTask | null;
  today: string;
  busy: boolean;
  error: string | null;
  onComplete: () => void;
}

function ReviewHeader({
  reviewTask,
  today,
  busy,
  error,
  onComplete,
}: ReviewHeaderProps) {
  return (
    <header className="flex flex-wrap items-start justify-between gap-2">
      <div className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Review</h1>
        <p className="text-base text-muted-foreground">
          Get clear, get current, get creative. A short pass over the lists
          keeps the system trustworthy.
        </p>
        {reviewTask !== null && (
          <p className="text-sm text-muted-foreground">
            {scheduledTaskStatusLabel(reviewTask, today)}
          </p>
        )}
        {error !== null && (
          <p className="text-base text-destructive">Error: {error}</p>
        )}
      </div>
      {reviewTask !== null && (
        <Button
          type="button"
          variant="linkStrong"
          size="sm"
          disabled={busy}
          onClick={onComplete}
        >
          Done it now
        </Button>
      )}
    </header>
  );
}

/** The review: what is loose, stalled or due. */
export function ReviewPage() {
  const auth = useAuth();
  const { user } = useCurrentUser();
  const navigate = useNavigate();
  const today = localToday(user?.timezone);
  const [busy, setBusy] = useState(false);
  const [completeError, setCompleteError] = useState<string | null>(null);
  const { data, loading, error, reload } = useApiResource(
    `/api/dashboard?date=${today}`,
    dashboardSchema,
    "Loading the review",
  );

  const reviewTask =
    data?.scheduledTasks.find((scheduledTask) => scheduledTask.builtIn) ?? null;

  async function completeReview(): Promise<void> {
    if (reviewTask === null) {
      return;
    }
    setBusy(true);
    setCompleteError(null);
    try {
      await requestParsed(
        `/api/scheduled-tasks/${reviewTask.id}/completions?date=${today}`,
        auth,
        scheduledTaskCompletionSchema,
        "Completing the review",
        { method: "POST", json: {} },
      );
      reload();
    } catch (err: unknown) {
      setCompleteError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  if (loading && data === null) {
    return <p className="text-base text-muted-foreground">Loading review…</p>;
  }
  if (data === null) {
    return <p className="text-base text-destructive">Error: {error}</p>;
  }

  return (
    <div className="flex flex-col gap-4">
      <ReviewHeader
        reviewTask={reviewTask}
        today={today}
        busy={busy}
        error={completeError}
        onComplete={() => void completeReview()}
      />

      <div className="grid gap-4 sm:grid-cols-4">
        <Card as="section" className="flex flex-col gap-1">
          <p className="text-sm text-muted-foreground">Inbox</p>
          <p className="text-3xl font-bold">{data.counts.inbox}</p>
          <Button
            type="button"
            variant="link"
            size="sm"
            className="self-start"
            onClick={() => navigate("inbox")}
          >
            Clarify
          </Button>
        </Card>
        <Card as="section" className="flex flex-col gap-1">
          <p className="text-sm text-muted-foreground">Active projects</p>
          <p className="text-3xl font-bold">{data.counts.activeProjects}</p>
          <Button
            type="button"
            variant="link"
            size="sm"
            className="self-start"
            onClick={() => navigate("projects")}
          >
            Review projects
          </Button>
        </Card>
        <Card as="section" className="flex flex-col gap-1">
          <p className="text-sm text-muted-foreground">Routines due</p>
          <p className="text-3xl font-bold">{data.counts.routinesDue}</p>
          <Button
            type="button"
            variant="link"
            size="sm"
            className="self-start"
            onClick={() => navigate("routines")}
          >
            Log effort
          </Button>
        </Card>
        <Card as="section" className="flex flex-col gap-1">
          <p className="text-sm text-muted-foreground">Scheduled tasks due</p>
          <p className="text-3xl font-bold">{data.counts.scheduledTasksDue}</p>
          <Button
            type="button"
            variant="link"
            size="sm"
            className="self-start"
            onClick={() => navigate("scheduledTasks")}
          >
            Open scheduled tasks
          </Button>
        </Card>
      </div>

      <Card as="section" className="flex flex-col gap-3">
        <div className="flex items-center justify-between gap-2">
          <h2 className="text-xl font-semibold">Stalled projects</h2>
          <Badge>{data.review.projectsWithoutNextAction.length}</Badge>
        </div>
        {data.review.projectsWithoutNextAction.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Every active project has a visible next action.
          </p>
        ) : (
          <ul className="flex flex-col gap-2">
            {data.review.projectsWithoutNextAction.map((project) => (
              <li
                key={project.id}
                className="flex flex-wrap items-center justify-between gap-2 rounded border bg-inset p-3"
              >
                <span className="text-base font-medium">{project.name}</span>
                <Button
                  type="button"
                  variant="secondary"
                  size="sm"
                  onClick={() => navigate("projects")}
                >
                  Add a next action
                </Button>
              </li>
            ))}
          </ul>
        )}
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <div className="flex items-center justify-between gap-2">
          <h2 className="text-xl font-semibold">Inbox to process</h2>
          <Badge>{data.inbox.length}</Badge>
        </div>
        {data.inbox.length === 0 ? (
          <p className="text-base text-muted-foreground">Inbox zero.</p>
        ) : (
          <ul className="flex flex-col gap-1">
            {data.inbox.map((task) => (
              <li key={task.id} className="text-base">
                {task.title}
              </li>
            ))}
          </ul>
        )}
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Routines to keep moving</h2>
        {data.routinesDue.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Every active routine is on track for this period.
          </p>
        ) : (
          <ul className="flex flex-col gap-1">
            {data.routinesDue.map((routine) => (
              <li key={routine.id} className="text-base">
                {routine.title} — {unfulfilledLabel(routine)}
              </li>
            ))}
          </ul>
        )}
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">
          Scheduled tasks to keep moving
        </h2>
        {data.scheduledTasksDue.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Every scheduled task is done for this period.
          </p>
        ) : (
          <ul className="flex flex-col gap-1">
            {data.scheduledTasksDue.map((task) => (
              <li key={task.id} className="text-base">
                {task.title} — {scheduledTaskCadenceLabel(task)} ·{" "}
                {scheduledTaskStatusLabel(task, today)}
              </li>
            ))}
          </ul>
        )}
      </Card>
    </div>
  );
}
