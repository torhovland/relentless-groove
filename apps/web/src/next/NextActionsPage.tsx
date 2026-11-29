import {
  areaListSchema,
  deletedSchema,
  projectListSchema,
  taskListSchema,
  taskSchema,
  type Task,
  type TaskStatus,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth } from "../auth";
import { Card } from "../components/Card";
import { requestParsed } from "../fetchAuthed";
import { TaskCard } from "../tasks/TaskCard";
import { TaskForm } from "../tasks/TaskForm";
import { taskTags } from "../tasks/taskTags";
import { useApiResource } from "../useApiResource";

/** Every actionable item, grouped by the context it needs. */
export function NextActionsPage() {
  const auth = useAuth();
  const [busyId, setBusyId] = useState<number | null>(null);
  const tasks = useApiResource(
    "/api/tasks?status=next",
    taskListSchema,
    "Loading next actions",
  );
  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );
  const areas = useApiResource("/api/areas", areaListSchema, "Loading areas");

  const projectList = projects.data?.projects ?? [];
  const areaList = areas.data?.areas ?? [];
  const list = tasks.data?.tasks ?? [];

  async function update(task: Task, patch: object): Promise<void> {
    setBusyId(task.id);
    try {
      await requestParsed(
        `/api/tasks/${task.id}`,
        auth,
        taskSchema,
        "Updating the task",
        { method: "PATCH", json: patch },
      );
      tasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  async function remove(task: Task): Promise<void> {
    setBusyId(task.id);
    try {
      await requestParsed(
        `/api/tasks/${task.id}`,
        auth,
        deletedSchema,
        "Deleting the task",
        { method: "DELETE" },
      );
      tasks.reload();
    } finally {
      setBusyId(null);
    }
  }

  const contexts = [
    ...new Set(
      list.flatMap((task) => {
        const tags = taskTags(task);
        return tags.length > 0 ? tags : ["No context"];
      }),
    ),
  ];

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Next actions</h1>
        <p className="text-base text-muted-foreground">
          The very next physical steps. Pick by context, energy and time.
        </p>
      </header>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Add a next action</h2>
        <TaskForm
          status="next"
          projects={projectList}
          areas={areaList}
          contextSuggestions={contexts.filter(
            (context) => context !== "No context",
          )}
          submitLabel="Add next action"
          onCreated={tasks.reload}
        />
      </Card>

      {tasks.error && (
        <p className="text-base text-destructive">Error: {tasks.error}</p>
      )}

      {contexts.map((context) => {
        const group = list.filter((task) => {
          const tags = taskTags(task);
          return (tags.length > 0 ? tags : ["No context"]).includes(context);
        });
        return (
          <Card as="section" key={context} className="flex flex-col gap-3">
            <h2 className="text-xl font-semibold">{context}</h2>
            <ul className="flex flex-col gap-2">
              {group.map((task) => (
                <li key={task.id}>
                  <TaskCard
                    task={task}
                    projects={projectList}
                    areas={areaList}
                    busy={busyId === task.id}
                    onStatusChange={(status: TaskStatus) =>
                      void update(task, { status })
                    }
                    onProjectChange={(projectId) =>
                      void update(task, { projectId })
                    }
                    onComplete={() => void update(task, { status: "done" })}
                    onDelete={() => void remove(task)}
                  />
                </li>
              ))}
            </ul>
          </Card>
        );
      })}

      {list.length === 0 && (
        <Card as="section">
          <p className="text-base text-muted-foreground">
            No next actions yet. Add one above, or clarify something from the
            inbox.
          </p>
        </Card>
      )}
    </div>
  );
}
