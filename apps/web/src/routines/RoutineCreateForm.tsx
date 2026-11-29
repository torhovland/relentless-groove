import {
  routineSchema,
  type Area,
  type Project,
  type RoutinePeriod,
  type RoutineUnit,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { Input } from "../components/Input";
import { Select } from "../components/Select";
import { requestParsed } from "../fetchAuthed";

const UNITS: RoutineUnit[] = ["minutes", "hours", "sessions", "items"];
const PERIODS: RoutinePeriod[] = ["day", "week", "month", "year"];

interface RoutineCreateFormProps {
  today: string;
  areas: Area[];
  projects: Project[];
  onCreated: () => void;
}

/** The new-routine form, kept out of the page's list rendering. */
export function RoutineCreateForm({
  today,
  areas,
  projects,
  onCreated,
}: RoutineCreateFormProps) {
  const auth = useAuth();
  const [title, setTitle] = useState("");
  const [cadenceAmount, setCadenceAmount] = useState("30");
  const [cadenceUnit, setCadenceUnit] = useState<RoutineUnit>("minutes");
  const [cadenceEvery, setCadenceEvery] = useState("1");
  const [cadencePeriod, setCadencePeriod] = useState<RoutinePeriod>("week");
  const [areaId, setAreaId] = useState("");
  const [projectId, setProjectId] = useState("");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  async function createRoutine(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    const amount = Number(cadenceAmount);
    const every = Number(cadenceEvery);
    if (title.trim() === "" || !Number.isFinite(amount) || amount <= 0) {
      return;
    }
    if (!Number.isFinite(every) || every < 1) {
      return;
    }
    setBusy(true);
    setError(null);
    try {
      await requestParsed(
        `/api/routines?date=${today}`,
        auth,
        routineSchema,
        "Creating the routine",
        {
          method: "POST",
          json: {
            title: title.trim(),
            cadenceAmount: amount,
            cadenceUnit,
            cadenceEvery: every,
            cadencePeriod,
            areaId: areaId === "" ? null : Number(areaId),
            projectId: projectId === "" ? null : Number(projectId),
          },
        },
      );
      setTitle("");
      onCreated();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  return (
    <Card as="section" className="flex flex-col gap-3">
      <h2 className="text-xl font-semibold">New routine</h2>
      <form
        className="grid gap-3 sm:grid-cols-2"
        onSubmit={(event) => void createRoutine(event)}
      >
        <label className="flex flex-col gap-1 text-sm text-muted-foreground sm:col-span-2">
          Routine
          <Input
            value={title}
            onChange={(event) => setTitle(event.target.value)}
            placeholder="Study Spanish"
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Amount each period
          <Input
            type="number"
            min="0"
            step="any"
            value={cadenceAmount}
            onChange={(event) => setCadenceAmount(event.target.value)}
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Every
          <Input
            type="number"
            min="1"
            step="1"
            value={cadenceEvery}
            onChange={(event) => setCadenceEvery(event.target.value)}
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Unit
          <Select
            value={cadenceUnit}
            onChange={(event) =>
              setCadenceUnit(event.target.value as RoutineUnit)
            }
          >
            {UNITS.map((unit) => (
              <option key={unit} value={unit}>
                {unit}
              </option>
            ))}
          </Select>
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Period
          <Select
            value={cadencePeriod}
            onChange={(event) =>
              setCadencePeriod(event.target.value as RoutinePeriod)
            }
          >
            {PERIODS.map((period) => (
              <option key={period} value={period}>
                {period}
              </option>
            ))}
          </Select>
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Area
          <Select
            value={areaId}
            onChange={(event) => setAreaId(event.target.value)}
          >
            <option value="">No area</option>
            {areas.map((area) => (
              <option key={area.id} value={area.id}>
                {area.name}
              </option>
            ))}
          </Select>
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Project
          <Select
            value={projectId}
            onChange={(event) => setProjectId(event.target.value)}
          >
            <option value="">No project</option>
            {projects.map((project) => (
              <option key={project.id} value={project.id}>
                {project.name}
              </option>
            ))}
          </Select>
        </label>
        <div className="flex items-center gap-2 sm:col-span-2">
          <Button
            type="submit"
            variant="primary"
            size="lg"
            disabled={busy || title.trim() === ""}
          >
            {busy ? "Saving…" : "Create routine"}
          </Button>
          {error && (
            <p className="text-base text-destructive">Error: {error}</p>
          )}
        </div>
      </form>
    </Card>
  );
}
