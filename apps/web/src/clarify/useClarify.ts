import {
  deletedSchema,
  projectSchema,
  routineSchema,
  scheduledTaskSchema,
  taskSchema,
  type Project,
  type RoutinePeriod,
  type Task,
} from "@relentless-groove/shared";
import { useState } from "react";
import { useAuth, type AuthState } from "../auth";
import { requestParsed } from "../fetchAuthed";
import { parseTags } from "../tasks/TagInput";
import { usePropDraft } from "../usePropDraft";
import type { ClarifyActionsProps } from "./ClarifyActions";
import type { WallClock } from "./clarify";

interface UseClarifyOptions {
  task: Task | null;
  projectList: Project[];
  contextTags: string[];
  delegates: string[];
  now: WallClock;
  onChanged: () => void;
}

function matchingProject(
  projects: Project[],
  name: string,
): Project | undefined {
  const normalized = name.trim().toLowerCase();
  return projects.find(
    (project) => project.name.trim().toLowerCase() === normalized,
  );
}

function requiredEvery(value: string): number {
  const every = Number(value);
  if (!Number.isFinite(every) || every < 1) {
    throw new Error("Enter how many periods the cadence spans.");
  }
  return every;
}

function requiredTitle(value: string): string {
  const title = value.trim();
  if (title === "") {
    throw new Error("Enter a title for the task.");
  }
  return title;
}

async function projectIdForDefer(
  auth: AuthState,
  projectList: Project[],
  typedName: string,
  taskTitle: string,
): Promise<number | null> {
  const name = typedName.trim() === "" ? taskTitle : typedName.trim();
  const existing = matchingProject(projectList, name);
  if (existing !== undefined) {
    return existing.id;
  }
  const created = await requestParsed(
    "/api/projects",
    auth,
    projectSchema,
    "Creating the project",
    { method: "POST", json: { name } },
  );
  return created.id;
}

/** The clarify panel's local form state and mutations. */
export function useClarify({
  task,
  projectList,
  contextTags,
  delegates,
  now,
  onChanged,
}: UseClarifyOptions) {
  const auth = useAuth();
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [delegateName, setDelegateName] = useState("");
  const [calendarDate, setCalendarDate] = useState(now.date);
  const [calendarTime, setCalendarTime] = useState("08:00");
  const [routineMinutes, setRoutineMinutes] = useState("30");
  const [routineEvery, setRoutineEvery] = useState("1");
  const [routinePeriod, setRoutinePeriod] = useState<RoutinePeriod>("week");
  const [scheduleEvery, setScheduleEvery] = useState("1");
  const [schedulePeriod, setSchedulePeriod] = useState<RoutinePeriod>("week");
  const [deferTags, setDeferTags] = useState("");
  const [multiAction, setMultiAction] = useState(false);
  const title = usePropDraft(
    task?.title ?? "",
    (left, right) => left === right,
  );
  const projectName = usePropDraft(
    title.value,
    (left, right) => left === right,
  );
  const [confirmingDelete, setConfirmingDelete] = useState(false);

  async function perform(action: () => Promise<void>): Promise<void> {
    setBusy(true);
    setError(null);
    try {
      await action();
      onChanged();
    } catch (err: unknown) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setBusy(false);
    }
  }

  async function patchTask(patch: Record<string, unknown>): Promise<void> {
    if (task === null) {
      return;
    }
    await requestParsed(
      `/api/tasks/${task.id}`,
      auth,
      taskSchema,
      "Clarifying the task",
      {
        method: "PATCH",
        json: { title: requiredTitle(title.value), ...patch },
      },
    );
  }

  async function removeTask(): Promise<void> {
    if (task === null) {
      return;
    }
    await requestParsed(
      `/api/tasks/${task.id}`,
      auth,
      deletedSchema,
      "Deleting the task",
      { method: "DELETE" },
    );
  }

  async function createRoutine(): Promise<void> {
    if (task === null) {
      return;
    }
    const minutes = Number(routineMinutes);
    if (!Number.isFinite(minutes) || minutes <= 0) {
      throw new Error("Enter the minutes for the routine.");
    }
    const every = requiredEvery(routineEvery);
    await requestParsed(
      `/api/routines?date=${now.date}`,
      auth,
      routineSchema,
      "Creating the routine",
      {
        method: "POST",
        json: {
          title: requiredTitle(title.value),
          cadenceAmount: minutes,
          cadenceUnit: "minutes",
          cadenceEvery: every,
          cadencePeriod: routinePeriod,
        },
      },
    );
    await removeTask();
  }

  async function createScheduledTask(): Promise<void> {
    if (task === null) {
      return;
    }
    const every = requiredEvery(scheduleEvery);
    await requestParsed(
      `/api/scheduled-tasks?date=${now.date}`,
      auth,
      scheduledTaskSchema,
      "Creating the scheduled task",
      {
        method: "POST",
        json: {
          title: requiredTitle(title.value),
          cadenceEvery: every,
          cadencePeriod: schedulePeriod,
        },
      },
    );
    await removeTask();
  }

  async function deferTask(): Promise<void> {
    if (task === null) {
      return;
    }
    const taskTitle = requiredTitle(title.value);
    const projectId = multiAction
      ? await projectIdForDefer(auth, projectList, projectName.value, taskTitle)
      : null;
    await patchTask({
      status: "next",
      contexts: parseTags(deferTags),
      projectId,
    });
  }

  const run = (action: () => Promise<void>) => () => void perform(action);

  const actions: ClarifyActionsProps = {
    busy,
    delegates,
    contextTags,
    projects: projectList,
    delegateName,
    setDelegateName,
    calendarDate,
    setCalendarDate,
    calendarTime,
    setCalendarTime,
    routineMinutes,
    setRoutineMinutes,
    routineEvery,
    setRoutineEvery,
    routinePeriod,
    setRoutinePeriod,
    scheduleEvery,
    setScheduleEvery,
    schedulePeriod,
    setSchedulePeriod,
    deferTags,
    setDeferTags,
    multiAction,
    setMultiAction,
    projectName: projectName.value,
    setProjectName: projectName.update,
    onDone: run(() => patchTask({ status: "done" })),
    onIncubate: run(() => patchTask({ status: "someday" })),
    onDelete: () => setConfirmingDelete(true),
    onDelegate: run(() =>
      patchTask({ status: "waiting", delegatedTo: delegateName.trim() }),
    ),
    onCalendar: run(() =>
      patchTask({
        status: "next",
        scheduledDate: calendarDate,
        scheduledTime: calendarTime,
      }),
    ),
    onRoutine: run(createRoutine),
    onSchedule: run(createScheduledTask),
    onDefer: run(deferTask),
  };

  return {
    actions,
    title: title.value,
    setTitle: title.update,
    busy,
    error,
    confirmingDelete,
    cancelDelete: () => setConfirmingDelete(false),
    confirmDelete: () => {
      setConfirmingDelete(false);
      void perform(removeTask);
    },
  };
}
