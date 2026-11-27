import {
  areaListSchema,
  deletedSchema,
  projectListSchema,
  routineListSchema,
  routineLogSchema,
  routineSchema,
  type Area,
  type Project,
  type Routine,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { Input } from "../components/Input";
import { useCurrentUser } from "../CurrentUserProvider";
import { requestParsed } from "../fetchAuthed";
import { localToday } from "../useToday";
import { useApiResource } from "../useApiResource";
import { RoutineCreateForm } from "./RoutineCreateForm";

function cadenceLabel(routine: Routine): string {
  return `${routine.cadenceAmount} ${routine.cadenceUnit} every ${routine.cadencePeriod}`;
}

interface RoutineCardProps {
  routine: Routine;
  areas: Area[];
  projects: Project[];
  busy: boolean;
  onLog: (routine: Routine, amount: number) => Promise<void>;
  onToggle: (routine: Routine) => void;
  onDelete: (routine: Routine) => void;
}

function RoutineCard({
  routine,
  areas,
  projects,
  busy,
  onLog,
  onToggle,
  onDelete,
}: RoutineCardProps) {
  const [amount, setAmount] = useState("");
  const [confirming, setConfirming] = useState(false);
  const area = areas.find((entry) => entry.id === routine.areaId);
  const project = projects.find((entry) => entry.id === routine.projectId);
  const percent = Math.min(
    100,
    Math.round((routine.progress.amount / routine.progress.target) * 100),
  );
  const parsedAmount = Number(amount);

  async function logEffort(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    if (!Number.isFinite(parsedAmount) || parsedAmount <= 0 || busy) {
      return;
    }
    await onLog(routine, parsedAmount);
    setAmount("");
  }

  return (
    <article className="flex flex-col gap-3 rounded-lg border bg-card p-4">
      <div className="flex flex-wrap items-start justify-between gap-2">
        <div>
          <h3 className="text-lg font-semibold">{routine.title}</h3>
          <p className="text-sm text-muted-foreground">
            {cadenceLabel(routine)}
            {area ? ` · ${area.name}` : ""}
            {project ? ` · ${project.name}` : ""}
          </p>
        </div>
        <div className="flex flex-wrap gap-2">
          {!routine.active && <Badge variant="outline">Paused</Badge>}
          {routine.active && routine.progress.complete && (
            <Badge variant="accent">Done this {routine.cadencePeriod}</Badge>
          )}
          {routine.active && routine.progress.due && (
            <Badge variant="danger">Due</Badge>
          )}
        </div>
      </div>

      <div className="flex flex-col gap-1">
        <div className="flex items-center justify-between text-sm text-muted-foreground">
          <span>
            {routine.progress.amount} / {routine.progress.target}{" "}
            {routine.cadenceUnit} this {routine.cadencePeriod}
          </span>
          <span>{percent}%</span>
        </div>
        <div
          role="progressbar"
          aria-valuenow={percent}
          aria-valuemin={0}
          aria-valuemax={100}
          aria-label={`${routine.title} progress`}
          className="h-2 overflow-hidden rounded-full bg-inset"
        >
          {/* The width is the measured share of the target, so it cannot be a
              static utility class. */}
          <div
            className="h-full rounded-full bg-primary"
            style={{ width: `${percent}%` }}
          />
        </div>
        <p className="text-sm text-muted-foreground">
          {routine.progress.periodStart} – {routine.progress.periodEnd}
        </p>
      </div>

      <form
        className="flex flex-col gap-2 sm:flex-row"
        onSubmit={(event) => void logEffort(event)}
      >
        <Input
          type="number"
          min="0"
          step="any"
          value={amount}
          onChange={(event) => setAmount(event.target.value)}
          placeholder={`Amount in ${routine.cadenceUnit}`}
          aria-label={`Amount completed for ${routine.title}`}
        />
        <Button
          type="submit"
          variant="primary"
          size="md"
          disabled={busy || !Number.isFinite(parsedAmount) || parsedAmount <= 0}
        >
          Log effort
        </Button>
      </form>

      <div className="flex flex-wrap gap-2">
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy}
          onClick={() => onToggle(routine)}
        >
          {routine.active ? "Pause" : "Resume"}
        </Button>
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
      </div>

      {confirming && (
        <ConfirmDialog
          title="Delete this routine?"
          description={`"${routine.title}" and its effort history will be removed for good.`}
          confirmLabel="Delete routine"
          busy={busy}
          onConfirm={() => {
            setConfirming(false);
            onDelete(routine);
          }}
          onCancel={() => setConfirming(false)}
          testId="delete-routine-dialog"
        />
      )}
    </article>
  );
}

/** Recurring commitments with a cadence, such as 30 minutes every week. */
export function RoutinesPage() {
  const auth = useAuth();
  const { user } = useCurrentUser();
  const today = localToday(user?.timezone);
  const [busyId, setBusyId] = useState<number | null>(null);

  const routines = useApiResource(
    `/api/routines?date=${today}`,
    routineListSchema,
    "Loading routines",
  );
  const areas = useApiResource("/api/areas", areaListSchema, "Loading areas");
  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );

  const routineList = routines.data?.routines ?? [];
  const areaList = areas.data?.areas ?? [];
  const projectList = projects.data?.projects ?? [];

  async function logEffort(routine: Routine, amount: number): Promise<void> {
    setBusyId(routine.id);
    try {
      await requestParsed(
        `/api/routines/${routine.id}/logs?date=${today}`,
        auth,
        routineLogSchema,
        "Logging the effort",
        { method: "POST", json: { amount } },
      );
      routines.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function toggle(routine: Routine): Promise<void> {
    setBusyId(routine.id);
    try {
      await requestParsed(
        `/api/routines/${routine.id}?date=${today}`,
        auth,
        routineSchema,
        "Updating the routine",
        { method: "PATCH", json: { active: !routine.active } },
      );
      routines.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function remove(routine: Routine): Promise<void> {
    setBusyId(routine.id);
    try {
      await requestParsed(
        `/api/routines/${routine.id}`,
        auth,
        deletedSchema,
        "Deleting the routine",
        { method: "DELETE" },
      );
      routines.reload();
    } finally {
      setBusyId(null);
    }
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Routines</h1>
        <p className="text-base text-muted-foreground">
          The work that needs a rhythm rather than a due date. Set a cadence,
          then log the effort you put in each period.
        </p>
      </header>

      <RoutineCreateForm
        today={today}
        areas={areaList}
        projects={projectList}
        onCreated={routines.reload}
      />

      {routines.error && (
        <p className="text-base text-destructive">Error: {routines.error}</p>
      )}

      {routineList.map((routine) => (
        <RoutineCard
          key={routine.id}
          routine={routine}
          areas={areaList}
          projects={projectList}
          busy={busyId === routine.id}
          onLog={logEffort}
          onToggle={(entry) => void toggle(entry)}
          onDelete={(entry) => void remove(entry)}
        />
      ))}

      {routineList.length === 0 && (
        <Card as="section">
          <p className="text-base text-muted-foreground">
            No routines yet. Add one above, for example “30 minutes every week”.
          </p>
        </Card>
      )}
    </div>
  );
}
