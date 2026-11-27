import {
  areaListSchema,
  deletedSchema,
  projectListSchema,
  projectSchema,
  taskListSchema,
  taskSchema,
  type Area,
  type Project,
  type ProjectStatus,
  type Task,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Badge } from "../components/Badge";
import { Button } from "../components/Button";
import { Card } from "../components/Card";
import { ConfirmDialog } from "../components/ConfirmDialog";
import { Input } from "../components/Input";
import { Select } from "../components/Select";
import { requestParsed } from "../fetchAuthed";
import { formatDayMonth } from "../dateFormat";
import { useApiResource } from "../useApiResource";

const PROJECT_STATUSES: ProjectStatus[] = ["active", "someday", "done"];

interface ProjectCardProps {
  project: Project;
  areas: Area[];
  nextActions: Task[];
  busy: boolean;
  onChange: (project: Project, patch: object) => void;
  onDelete: (project: Project) => void;
  onAddAction: (project: Project, title: string) => Promise<void>;
}

function ProjectCard({
  project,
  areas,
  nextActions,
  busy,
  onChange,
  onDelete,
  onAddAction,
}: ProjectCardProps) {
  const [title, setTitle] = useState("");
  const [confirming, setConfirming] = useState(false);
  const area = areas.find((entry) => entry.id === project.areaId);

  async function addAction(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    if (title.trim() === "" || busy) {
      return;
    }
    await onAddAction(project, title.trim());
    setTitle("");
  }

  return (
    <article className="flex flex-col gap-3 rounded-lg border bg-card p-4">
      <div className="flex flex-wrap items-start justify-between gap-2">
        <div>
          <h3 className="text-lg font-semibold">{project.name}</h3>
          {project.outcome && (
            <p className="text-base text-muted-foreground">{project.outcome}</p>
          )}
        </div>
        <Badge className="capitalize">{project.status}</Badge>
      </div>

      <div className="flex flex-wrap gap-2">
        {area && <Badge variant="outline">{area.name}</Badge>}
        {project.dueDate && (
          <Badge variant="outline">Due {formatDayMonth(project.dueDate)}</Badge>
        )}
        {nextActions.length === 0 ? (
          <Badge variant="danger">No next action</Badge>
        ) : (
          <Badge>{nextActions.length} next</Badge>
        )}
      </div>

      {nextActions.length > 0 && (
        <ul className="flex flex-col gap-1 text-base">
          {nextActions.map((task) => (
            <li key={task.id} className="flex gap-2">
              <span aria-hidden="true" className="text-primary">
                →
              </span>
              <span>{task.title}</span>
            </li>
          ))}
        </ul>
      )}

      <form
        className="flex flex-col gap-2 sm:flex-row"
        onSubmit={(event) => void addAction(event)}
      >
        <Input
          value={title}
          onChange={(event) => setTitle(event.target.value)}
          placeholder="Add the next action"
          aria-label={`Next action for ${project.name}`}
        />
        <Button
          type="submit"
          variant="secondary"
          size="md"
          disabled={busy || title.trim() === ""}
        >
          Add action
        </Button>
      </form>

      <div className="flex flex-wrap items-end gap-2">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Status
          <Select
            value={project.status}
            disabled={busy}
            onChange={(event) =>
              onChange(project, {
                status: event.target.value as ProjectStatus,
              })
            }
          >
            {PROJECT_STATUSES.map((status) => (
              <option key={status} value={status}>
                {status}
              </option>
            ))}
          </Select>
        </label>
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
          title="Delete this project?"
          description={`"${project.name}" will be removed. Its tasks stay, but lose the project.`}
          confirmLabel="Delete project"
          busy={busy}
          onConfirm={() => {
            setConfirming(false);
            onDelete(project);
          }}
          onCancel={() => setConfirming(false)}
          testId="delete-project-dialog"
        />
      )}
    </article>
  );
}

/** Outcomes that need more than one action, and the next step for each. */
export function ProjectsPage() {
  const auth = useAuth();
  const [busyId, setBusyId] = useState<number | null>(null);
  const [name, setName] = useState("");
  const [outcome, setOutcome] = useState("");
  const [areaId, setAreaId] = useState("");
  const [dueDate, setDueDate] = useState("");
  const [error, setError] = useState<string | null>(null);

  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );
  const tasks = useApiResource("/api/tasks", taskListSchema, "Loading tasks");
  const areas = useApiResource("/api/areas", areaListSchema, "Loading areas");

  const projectList = projects.data?.projects ?? [];
  const taskList = tasks.data?.tasks ?? [];
  const areaList = areas.data?.areas ?? [];

  async function createProject(event: React.FormEvent): Promise<void> {
    event.preventDefault();
    if (name.trim() === "") return;
    setError(null);
    try {
      await requestParsed(
        "/api/projects",
        auth,
        projectSchema,
        "Creating the project",
        {
          method: "POST",
          json: {
            name: name.trim(),
            outcome: outcome.trim() === "" ? null : outcome.trim(),
            areaId: areaId === "" ? null : Number(areaId),
            dueDate: dueDate === "" ? null : dueDate,
          },
        },
      );
      setName("");
      setOutcome("");
      setAreaId("");
      setDueDate("");
      projects.reload();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    }
  }

  async function update(project: Project, patch: object): Promise<void> {
    setBusyId(project.id);
    try {
      await requestParsed(
        `/api/projects/${project.id}`,
        auth,
        projectSchema,
        "Updating the project",
        { method: "PATCH", json: patch },
      );
      projects.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function remove(project: Project): Promise<void> {
    setBusyId(project.id);
    try {
      await requestParsed(
        `/api/projects/${project.id}`,
        auth,
        deletedSchema,
        "Deleting the project",
        { method: "DELETE" },
      );
      projects.reload();
      tasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function addAction(project: Project, title: string): Promise<void> {
    setBusyId(project.id);
    try {
      await requestParsed("/api/tasks", auth, taskSchema, "Adding the action", {
        method: "POST",
        json: { title, status: "next", projectId: project.id },
      });
      tasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Projects</h1>
        <p className="text-base text-muted-foreground">
          Every outcome that needs more than one action. A project without a
          next action is stalled.
        </p>
      </header>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">New project</h2>
        <form
          className="grid gap-3 sm:grid-cols-2"
          onSubmit={(event) => void createProject(event)}
        >
          <label className="flex flex-col gap-1 text-sm text-muted-foreground">
            Name
            <Input
              value={name}
              onChange={(event) => setName(event.target.value)}
              placeholder="Move house"
            />
          </label>
          <label className="flex flex-col gap-1 text-sm text-muted-foreground">
            Outcome
            <Input
              value={outcome}
              onChange={(event) => setOutcome(event.target.value)}
              placeholder="Keys handed over"
            />
          </label>
          <label className="flex flex-col gap-1 text-sm text-muted-foreground">
            Area
            <Select
              value={areaId}
              onChange={(event) => setAreaId(event.target.value)}
            >
              <option value="">No area</option>
              {areaList.map((area) => (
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
          <div className="flex items-center gap-2 sm:col-span-2">
            <Button
              type="submit"
              variant="primary"
              size="lg"
              disabled={name.trim() === ""}
            >
              Create project
            </Button>
            {error && (
              <p className="text-base text-destructive">Error: {error}</p>
            )}
          </div>
        </form>
      </Card>

      {projectList.map((project) => (
        <ProjectCard
          key={project.id}
          project={project}
          areas={areaList}
          nextActions={taskList.filter(
            (task) => task.projectId === project.id && task.status === "next",
          )}
          busy={busyId === project.id}
          onChange={(entry, patch) => void update(entry, patch)}
          onDelete={(entry) => void remove(entry)}
          onAddAction={addAction}
        />
      ))}

      {projectList.length === 0 && (
        <Card as="section">
          <p className="text-base text-muted-foreground">
            No projects yet. Create one above when an outcome needs more than
            one action.
          </p>
        </Card>
      )}
    </div>
  );
}
