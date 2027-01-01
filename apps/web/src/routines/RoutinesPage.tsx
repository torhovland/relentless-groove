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
  type RoutineUpdate,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { useCurrentUser } from "../CurrentUserProvider";
import { requestParsed } from "../fetchAuthed";
import { localToday } from "../useToday";
import { useApiResource } from "../useApiResource";
import {
  amountLabel,
  cadenceLabel,
  sortByUnfulfilled,
  unfulfilledLabel,
} from "./cadence";
import { RoutineCreateForm } from "./RoutineCreateForm";
import { RoutineEditForm } from "./RoutineEditForm";
import { RoutineEffortForm } from "./RoutineEffortForm";

interface RoutineCardProps {
  routine: Routine;
  areas: Area[];
  projects: Project[];
  busy: boolean;
  onLog: (routine: Routine, amount: number) => Promise<void>;
  onStartTimer: (routine: Routine) => Promise<void>;
  onStopTimer: (routine: Routine) => Promise<void>;
  onToggle: (routine: Routine) => void;
  onUpdate: (routine: Routine, update: RoutineUpdate) => Promise<void>;
  onDelete: (routine: Routine) => void;
}

function RoutineCard({
  routine,
  areas,
  projects,
  busy,
  onLog,
  onStartTimer,
  onStopTimer,
  onToggle,
  onUpdate,
  onDelete,
}: RoutineCardProps) {
  const [confirming, setConfirming] = useState(false);
  const [editing, setEditing] = useState(false);
  const area = areas.find((entry) => entry.id === routine.areaId);
  const project = projects.find((entry) => entry.id === routine.projectId);
  const percent = Math.min(
    100,
    Math.round((routine.progress.amount / routine.progress.target) * 100),
  );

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
          {routine.active && (
            <Badge
              variant={
                routine.progress.complete
                  ? "accent"
                  : routine.progress.amount > 0
                    ? "outline"
                    : "danger"
              }
            >
              {unfulfilledLabel(routine)}
            </Badge>
          )}
        </div>
      </div>

      <div className="flex flex-col gap-1">
        <div className="flex items-center justify-between text-sm text-muted-foreground">
          <span>
            {amountLabel(routine.progress.amount, routine.cadenceUnit)} /{" "}
            {amountLabel(routine.progress.target, routine.cadenceUnit)} this{" "}
            {routine.cadencePeriod}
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

      {editing ? (
        <RoutineEditForm
          routine={routine}
          busy={busy}
          onSave={async (entry, update) => {
            await onUpdate(entry, update);
            setEditing(false);
          }}
          onCancel={() => setEditing(false)}
        />
      ) : (
        <RoutineEffortForm
          routine={routine}
          busy={busy}
          onLog={onLog}
          onStartTimer={onStartTimer}
          onStopTimer={onStopTimer}
        />
      )}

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
          variant="secondary"
          size="sm"
          disabled={busy}
          onClick={() => setEditing((value) => !value)}
        >
          {editing ? "Cancel edit" : "Edit"}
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

/** Routine commitments with a cadence, such as 30 minutes every week. */
export function RoutinesPage() {
  const auth = useAuth();
  const { user } = useCurrentUser();
  const today = localToday(user?.timezone);
  const [busyId, setBusyId] = useState<number | null>(null);

  const routines = useApiResource(
    `/api/routines?date=${today}`,
    routineListSchema,
    "Loading routines",
    { pollIntervalMs: 5_000 },
  );
  const areas = useApiResource("/api/areas", areaListSchema, "Loading areas");
  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );

  const routineList = sortByUnfulfilled(routines.data?.routines ?? []);
  const areaList = areas.data?.areas ?? [];
  const projectList = projects.data?.projects ?? [];

  function replaceRoutine(next: Routine): void {
    routines.setData((current) =>
      current === null
        ? current
        : {
            routines: current.routines.map((entry) =>
              entry.id === next.id ? next : entry,
            ),
          },
    );
  }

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

  async function changeTimer(
    routine: Routine,
    action: "start" | "stop",
  ): Promise<void> {
    setBusyId(routine.id);
    try {
      const updated = await requestParsed(
        `/api/routines/${routine.id}/timer/${action}?date=${today}`,
        auth,
        routineSchema,
        action === "start" ? "Starting the timer" : "Stopping the timer",
        { method: "POST" },
      );
      replaceRoutine(updated);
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

  async function update(routine: Routine, patch: RoutineUpdate): Promise<void> {
    setBusyId(routine.id);
    try {
      await requestParsed(
        `/api/routines/${routine.id}?date=${today}`,
        auth,
        routineSchema,
        "Updating the routine",
        { method: "PATCH", json: patch },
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
          onStartTimer={(entry) => changeTimer(entry, "start")}
          onStopTimer={(entry) => changeTimer(entry, "stop")}
          onToggle={(entry) => void toggle(entry)}
          onUpdate={update}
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
