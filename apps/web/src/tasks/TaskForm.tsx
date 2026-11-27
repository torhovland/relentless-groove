import {
  taskSchema,
  type Area,
  type Project,
  type TaskStatus,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Button } from "../components/Button";
import { Input } from "../components/Input";
import { Select } from "../components/Select";
import { Textarea } from "../components/Textarea";
import { requestParsed } from "../fetchAuthed";

interface TaskFormProps {
  status: TaskStatus;
  projects: Project[];
  areas: Area[];
  onCreated: () => void;
  /** The form's submit label, such as "Add next action". */
  submitLabel: string;
}

/** The fuller task form behind the Next actions and project pages. */
export function TaskForm({
  status,
  projects,
  areas,
  onCreated,
  submitLabel,
}: TaskFormProps) {
  const auth = useAuth();
  const [title, setTitle] = useState("");
  const [context, setContext] = useState("");
  const [projectId, setProjectId] = useState("");
  const [areaId, setAreaId] = useState("");
  const [dueDate, setDueDate] = useState("");
  const [scheduledDate, setScheduledDate] = useState("");
  const [notes, setNotes] = useState("");
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);

  async function submit(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    if (title.trim() === "" || busy) {
      return;
    }
    setBusy(true);
    setError(null);
    try {
      await requestParsed("/api/tasks", auth, taskSchema, "Adding the task", {
        method: "POST",
        json: {
          title: title.trim(),
          status,
          context: context.trim() === "" ? null : context.trim(),
          projectId: projectId === "" ? null : Number(projectId),
          areaId: areaId === "" ? null : Number(areaId),
          dueDate: dueDate === "" ? null : dueDate,
          scheduledDate: scheduledDate === "" ? null : scheduledDate,
          notes: notes.trim() === "" ? null : notes.trim(),
        },
      });
      setTitle("");
      setContext("");
      setProjectId("");
      setAreaId("");
      setDueDate("");
      setScheduledDate("");
      setNotes("");
      onCreated();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  return (
    <form
      className="flex flex-col gap-3"
      onSubmit={(event) => void submit(event)}
    >
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Task
        <Input
          value={title}
          onChange={(event) => setTitle(event.target.value)}
          placeholder="Call the dentist"
        />
      </label>
      <div className="grid gap-3 sm:grid-cols-2">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Context
          <Input
            value={context}
            onChange={(event) => setContext(event.target.value)}
            placeholder="@phone"
          />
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
          Due date
          <Input
            type="date"
            value={dueDate}
            onChange={(event) => setDueDate(event.target.value)}
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Scheduled
          <Input
            type="date"
            value={scheduledDate}
            onChange={(event) => setScheduledDate(event.target.value)}
          />
        </label>
      </div>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Notes
        <Textarea
          rows={2}
          value={notes}
          onChange={(event) => setNotes(event.target.value)}
        />
      </label>
      <div className="flex items-center gap-2">
        <Button
          type="submit"
          variant="primary"
          size="lg"
          disabled={busy || title.trim() === ""}
        >
          {busy ? "Saving…" : submitLabel}
        </Button>
        {error && <p className="text-base text-destructive">Error: {error}</p>}
      </div>
    </form>
  );
}
