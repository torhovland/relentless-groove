import { dashboardSchema } from "@relentless-groove/shared";
import { useMemo } from "react";
import { ClarifyPanel } from "../clarify/ClarifyPanel";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { useCurrentUser } from "../CurrentUserProvider";
import { useNavigate } from "../navigation";
import { amountLabel, cadenceLabel } from "../routines/cadence";
import { CaptureForm } from "../tasks/CaptureForm";
import { TaskCard } from "../tasks/TaskCard";
import { localNow, localToday } from "../useToday";
import { useApiResource } from "../useApiResource";
import { NextActionsPanel } from "./NextActionsPanel";
import { useNextActionsWork } from "./useNextActionsWork";

/** The day's actions, due routines and a shortcut into the weekly review. */
export function TodayPage() {
  const { user } = useCurrentUser();
  const navigate = useNavigate();
  const today = localToday(user?.timezone);
  const now = useMemo(() => localNow(user?.timezone), [user?.timezone]);
  const { data, loading, error, reload } = useApiResource(
    `/api/dashboard?date=${today}`,
    dashboardSchema,
    "Loading today",
  );
  const work = useNextActionsWork({ date: today, onChanged: reload });

  if (loading && data === null) {
    return <p className="text-base text-muted-foreground">Loading today…</p>;
  }
  if (data === null) {
    return <p className="text-base text-destructive">Error: {error}</p>;
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Today</h1>
        <p className="text-base text-muted-foreground">
          Capture what is on your mind, then work the next actions and routines
          that are due.
        </p>
      </header>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Capture</h2>
        <CaptureForm onCaptured={reload} />
      </Card>

      {data.inbox.length > 0 && (
        <ClarifyPanel
          key={data.inbox[0]?.id ?? "clarify"}
          inbox={data.inbox}
          contextTags={data.contextTags}
          delegates={data.delegates}
          now={now}
          onChanged={reload}
        />
      )}

      <NextActionsPanel
        tasks={data.nextActions}
        routines={data.routines}
        now={now}
        busy={work.busy}
        error={work.error}
        onComplete={work.complete}
        onLog={work.log}
      />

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
            Clarify inbox
          </Button>
        </Card>
        <Card as="section" className="flex flex-col gap-1">
          <p className="text-sm text-muted-foreground">Next actions</p>
          <p className="text-3xl font-bold">{data.counts.next}</p>
          <Button
            type="button"
            variant="link"
            size="sm"
            className="self-start"
            onClick={() => navigate("next")}
          >
            Open next actions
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
            Open routines
          </Button>
        </Card>
      </div>

      <Card as="section" className="flex flex-col gap-3">
        <div className="flex items-center justify-between gap-2">
          <h2 className="text-xl font-semibold">Scheduled for today</h2>
          <Badge>{data.today.length}</Badge>
        </div>
        {data.today.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Nothing scheduled or due today. Pick a next action or take a little
            time for a routine.
          </p>
        ) : (
          <ul className="flex flex-col gap-2">
            {data.today.map((task) => (
              <li key={task.id}>
                <TaskCard
                  task={task}
                  projects={[]}
                  areas={[]}
                  onComplete={() => work.complete(task)}
                />
              </li>
            ))}
          </ul>
        )}
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <div className="flex items-center justify-between gap-2">
          <h2 className="text-xl font-semibold">Routines to keep moving</h2>
          <Badge>{data.routinesDue.length}</Badge>
        </div>
        {data.routinesDue.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Every active routine is on track for this period.
          </p>
        ) : (
          <ul className="flex flex-col gap-2">
            {data.routinesDue.map((routine) => (
              <li
                key={routine.id}
                className="flex flex-wrap items-center justify-between gap-2 rounded border bg-inset p-3"
              >
                <div>
                  <p className="text-base font-medium">{routine.title}</p>
                  <p className="text-sm text-muted-foreground">
                    {cadenceLabel(routine)} ·{" "}
                    {amountLabel(routine.progress.amount, routine.cadenceUnit)}{" "}
                    of{" "}
                    {amountLabel(routine.progress.target, routine.cadenceUnit)}{" "}
                    done this {routine.cadencePeriod}
                  </p>
                </div>
                <Button
                  type="button"
                  variant="secondary"
                  size="sm"
                  onClick={() => navigate("routines")}
                >
                  Log effort
                </Button>
              </li>
            ))}
          </ul>
        )}
      </Card>

      <div className="flex flex-wrap gap-2">
        <Button
          type="button"
          variant="primary"
          size="lg"
          onClick={() => navigate("review")}
        >
          Start the weekly review
        </Button>
      </div>
    </div>
  );
}
