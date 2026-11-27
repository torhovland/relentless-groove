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
import { CaptureForm } from "../tasks/CaptureForm";
import { TaskCard } from "../tasks/TaskCard";
import { useApiResource } from "../useApiResource";

/** The capture inbox: everything waits here until it is clarified. */
export function InboxPage() {
  const auth = useAuth();
  const [busyId, setBusyId] = useState<number | null>(null);
  const tasks = useApiResource(
    "/api/tasks?status=inbox",
    taskListSchema,
    "Loading the inbox",
  );
  const projects = useApiResource(
    "/api/projects",
    projectListSchema,
    "Loading projects",
  );
  const areas = useApiResource("/api/areas", areaListSchema, "Loading areas");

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

  const list = tasks.data?.tasks ?? [];
  const projectList = projects.data?.projects ?? [];
  const areaList = areas.data?.areas ?? [];

  return (
    <div className="flex flex-col gap-4">
      <header className="flex flex-col gap-1">
        <h1 className="text-3xl font-bold tracking-tight">Inbox</h1>
        <p className="text-base text-muted-foreground">
          Clarify each item: make it a next action, hand it to someone else,
          park it for later, or finish it now.
        </p>
      </header>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">Capture</h2>
        <CaptureForm onCaptured={tasks.reload} />
      </Card>

      <Card as="section" className="flex flex-col gap-3">
        <h2 className="text-xl font-semibold">
          {list.length === 0 ? "Inbox zero" : `${list.length} to clarify`}
        </h2>
        {tasks.error && (
          <p className="text-base text-destructive">Error: {tasks.error}</p>
        )}
        {list.length === 0 ? (
          <p className="text-base text-muted-foreground">
            Nothing waiting. Keep capturing as things come up.
          </p>
        ) : (
          <ul className="flex flex-col gap-2">
            {list.map((task) => (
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
                  onDelete={() => void remove(task)}
                />
              </li>
            ))}
          </ul>
        )}
      </Card>
    </div>
  );
}
