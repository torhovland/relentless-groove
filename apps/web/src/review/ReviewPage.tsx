import { dashboardSchema } from "@relentless-groove/shared";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { useCurrentUser } from "../CurrentUserProvider";
import { useNavigate } from "../navigation";
import { amountLabel } from "../routines/cadence";
import { localToday } from "../useToday";
import { useApiResource } from "../useApiResource";

/** The weekly review: what is loose, stalled or due. */
export function ReviewPage() {
  const { user } = useCurrentUser();
  const navigate = useNavigate();
  const today = localToday(user?.timezone);
  const { data, loading, error } = useApiResource(
    `/api/dashboard?date=${today}`,
    dashboardSchema,
    "Loading the weekly review",
  );

  if (loading && data === null) {
    return <p className="text-base text-muted-foreground">Loading review…</p>;
  }
  if (data === null) {
    return <p className="text-base text-destructive">Error: {error}</p>;
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Weekly review</h1>
        <p className="text-base text-muted-foreground">
          Get clear, get current, get creative. A short pass over the lists
          keeps the system trustworthy.
        </p>
      </header>

      <div className="grid gap-4 sm:grid-cols-3">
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
                {routine.title} —{" "}
                {amountLabel(routine.progress.amount, routine.cadenceUnit)} of{" "}
                {amountLabel(routine.progress.target, routine.cadenceUnit)} this{" "}
                {routine.cadencePeriod}
              </li>
            ))}
          </ul>
        )}
      </Card>
    </div>
  );
}
