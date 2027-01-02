import {
  cadenceRange,
  dateSchema,
  overduePercent,
  type Area,
  type AreaCreate,
  type AreaUpdate,
  type Project,
  type ProjectCreate,
  type ProjectStatus,
  type ProjectUpdate,
  type Routine,
  type RoutineCreate,
  type RoutineLog,
  type RoutineLogCreate,
  type RoutineUpdate,
  type ScheduledTask,
  type ScheduledTaskCompletion,
  type ScheduledTaskCompletionCreate,
  type ScheduledTaskCreate,
  type ScheduledTaskUpdate,
  type Task,
  type TaskCreate,
  type TaskUpdate,
} from "@relentless-groove/shared";
import type {
  AreaStore,
  ProjectStore,
  RoutineStore,
  ScheduledTaskStore,
  TaskFilter,
  TaskStore,
} from "../gtd/stores.js";
import { timerElapsedMinutes } from "../gtd/timer.js";

const NOW = "2026-11-27T09:00:00.000Z";

function nextId(rows: { id: number }[]): number {
  return rows.reduce((max, row) => Math.max(max, row.id), 0) + 1;
}

/** Mirrors the production store's `contexts`/`context` compatibility rule. */
function writtenContexts(input: {
  context?: string | null | undefined;
  contexts?: string[] | undefined;
}): string[] | undefined {
  if (input.contexts !== undefined) {
    return input.contexts;
  }
  if (input.context === undefined) {
    return undefined;
  }
  return input.context === null || input.context === "" ? [] : [input.context];
}

export function memoryAreaStore(): AreaStore {
  const rows: Area[] = [];
  return {
    list: () => Promise.resolve([...rows]),
    create: (userId, input: AreaCreate) => {
      const area: Area = {
        id: nextId(rows),
        name: input.name,
        description: input.description ?? null,
        position: input.position ?? 0,
        createdAt: NOW,
        updatedAt: NOW,
      };
      rows.push(area);
      void userId;
      return Promise.resolve(area);
    },
    update: (_userId, id, input: AreaUpdate) => {
      const area = rows.find((row) => row.id === id);
      if (!area) return Promise.resolve(null);
      if (input.name !== undefined) area.name = input.name;
      if (input.description !== undefined) area.description = input.description;
      if (input.position !== undefined) area.position = input.position;
      return Promise.resolve(area);
    },
    remove: (_userId, id) => {
      const index = rows.findIndex((row) => row.id === id);
      if (index === -1) return Promise.resolve(false);
      rows.splice(index, 1);
      return Promise.resolve(true);
    },
  };
}

export function memoryProjectStore(): ProjectStore {
  const rows: Project[] = [];
  return {
    list: (_userId, status?: ProjectStatus) =>
      Promise.resolve(
        rows.filter((row) => status === undefined || row.status === status),
      ),
    create: (_userId, input: ProjectCreate) => {
      const project: Project = {
        id: nextId(rows),
        name: input.name,
        outcome: input.outcome ?? null,
        status: input.status,
        areaId: input.areaId ?? null,
        dueDate: input.dueDate ?? null,
        createdAt: NOW,
        updatedAt: NOW,
      };
      rows.push(project);
      return Promise.resolve(project);
    },
    update: (_userId, id, input: ProjectUpdate) => {
      const project = rows.find((row) => row.id === id);
      if (!project) return Promise.resolve(null);
      if (input.name !== undefined) project.name = input.name;
      if (input.outcome !== undefined) project.outcome = input.outcome;
      if (input.status !== undefined) project.status = input.status;
      if (input.areaId !== undefined) project.areaId = input.areaId;
      if (input.dueDate !== undefined) project.dueDate = input.dueDate;
      return Promise.resolve(project);
    },
    remove: (_userId, id) => {
      const index = rows.findIndex((row) => row.id === id);
      if (index === -1) return Promise.resolve(false);
      rows.splice(index, 1);
      return Promise.resolve(true);
    },
  };
}

export function memoryTaskStore(): TaskStore {
  const rows: Task[] = [];
  return {
    list: (_userId, filter: TaskFilter = {}) =>
      Promise.resolve(
        rows.filter(
          (row) =>
            (filter.status === undefined || row.status === filter.status) &&
            (filter.projectId === undefined ||
              row.projectId === filter.projectId) &&
            (filter.areaId === undefined || row.areaId === filter.areaId),
        ),
      ),
    create: (_userId, input: TaskCreate) => {
      const contexts = writtenContexts(input) ?? [];
      const task: Task = {
        id: nextId(rows),
        title: input.title,
        notes: input.notes ?? null,
        status: input.status,
        context: contexts[0] ?? null,
        contexts,
        delegatedTo: input.delegatedTo ?? null,
        projectId: input.projectId ?? null,
        areaId: input.areaId ?? null,
        dueDate: input.dueDate ?? null,
        scheduledDate: input.scheduledDate ?? null,
        scheduledTime: input.scheduledTime ?? null,
        completedAt: input.status === "done" ? NOW : null,
        createdAt: NOW,
        updatedAt: NOW,
      };
      rows.push(task);
      return Promise.resolve(task);
    },
    update: (_userId, id, input: TaskUpdate) => {
      const task = rows.find((row) => row.id === id);
      if (!task) return Promise.resolve(null);
      if (input.title !== undefined) task.title = input.title;
      if (input.notes !== undefined) task.notes = input.notes;
      if (input.contexts !== undefined || input.context !== undefined) {
        const contexts = writtenContexts(input) ?? [];
        task.contexts = contexts;
        task.context = contexts[0] ?? null;
      }
      if (input.delegatedTo !== undefined) {
        task.delegatedTo = input.delegatedTo;
      }
      if (input.projectId !== undefined) task.projectId = input.projectId;
      if (input.areaId !== undefined) task.areaId = input.areaId;
      if (input.dueDate !== undefined) task.dueDate = input.dueDate;
      if (input.scheduledDate !== undefined) {
        task.scheduledDate = input.scheduledDate;
      }
      if (input.scheduledTime !== undefined) {
        task.scheduledTime = input.scheduledTime;
      }
      if (input.status !== undefined) {
        task.status = input.status;
        task.completedAt = input.status === "done" ? NOW : null;
      }
      return Promise.resolve(task);
    },
    remove: (_userId, id) => {
      const index = rows.findIndex((row) => row.id === id);
      if (index === -1) return Promise.resolve(false);
      rows.splice(index, 1);
      return Promise.resolve(true);
    },
  };
}

export function memoryRoutineStore(): RoutineStore {
  const rows: Routine[] = [];
  const logs: RoutineLog[] = [];

  function progress(row: Routine, today: string): Routine["progress"] {
    const range = cadenceRange(today, row.cadencePeriod, row.cadenceEvery);
    const routineLogs = logs.filter((log) => log.routineId === row.id);
    const amount = routineLogs
      .filter((log) => log.date >= range.start && log.date <= range.end)
      .reduce((total, log) => total + log.amount, 0);
    const lastActivityDate = routineLogs.reduce<string | null>(
      (latest, log) =>
        latest === null || log.date > latest ? log.date : latest,
      null,
    );
    return {
      periodStart: range.start,
      periodEnd: range.end,
      amount,
      target: row.cadenceAmount,
      remaining: Math.max(0, row.cadenceAmount - amount),
      complete: amount >= row.cadenceAmount,
      due: amount < row.cadenceAmount,
      lastActivityDate,
      overduePercent: overduePercent(
        lastActivityDate,
        today,
        row.cadencePeriod,
        row.cadenceEvery,
        row.createdAt.slice(0, 10),
      ),
    };
  }

  return {
    list: (_userId, today) =>
      Promise.resolve(
        rows.map((row) => ({ ...row, progress: progress(row, today) })),
      ),
    create: (_userId, input: RoutineCreate, today) => {
      const routine: Routine = {
        id: nextId(rows),
        title: input.title,
        notes: input.notes ?? null,
        cadenceAmount: input.cadenceAmount,
        cadenceUnit: input.cadenceUnit,
        cadenceEvery: input.cadenceEvery,
        cadencePeriod: input.cadencePeriod,
        areaId: input.areaId ?? null,
        projectId: input.projectId ?? null,
        active: input.active ?? true,
        timerStartedAt: null,
        progress: {
          periodStart: today,
          periodEnd: today,
          amount: 0,
          target: input.cadenceAmount,
          remaining: input.cadenceAmount,
          complete: false,
          due: true,
          lastActivityDate: null,
          overduePercent: 100,
        },
        createdAt: NOW,
        updatedAt: NOW,
      };
      rows.push(routine);
      return Promise.resolve({
        ...routine,
        progress: progress(routine, today),
      });
    },
    update: (_userId, id, input: RoutineUpdate, today) => {
      const routine = rows.find((row) => row.id === id);
      if (!routine) return Promise.resolve(null);
      if (input.title !== undefined) routine.title = input.title;
      if (input.notes !== undefined) routine.notes = input.notes;
      if (input.cadenceAmount !== undefined) {
        routine.cadenceAmount = input.cadenceAmount;
      }
      if (input.cadenceUnit !== undefined)
        routine.cadenceUnit = input.cadenceUnit;
      if (input.cadenceEvery !== undefined) {
        routine.cadenceEvery = input.cadenceEvery;
      }
      if (input.cadencePeriod !== undefined) {
        routine.cadencePeriod = input.cadencePeriod;
      }
      if (input.areaId !== undefined) routine.areaId = input.areaId;
      if (input.projectId !== undefined) routine.projectId = input.projectId;
      if (input.active !== undefined) routine.active = input.active;
      return Promise.resolve({
        ...routine,
        progress: progress(routine, today),
      });
    },
    remove: (_userId, id) => {
      const index = rows.findIndex((row) => row.id === id);
      if (index === -1) return Promise.resolve(false);
      rows.splice(index, 1);
      return Promise.resolve(true);
    },
    addLog: (_userId, routineId, input: RoutineLogCreate, today) => {
      const routine = rows.find((row) => row.id === routineId);
      if (!routine) return Promise.resolve(null);
      const log: RoutineLog = {
        id: nextId(logs),
        routineId,
        date: input.date ?? today,
        amount: input.amount,
        note: input.note ?? null,
        createdAt: NOW,
      };
      logs.push(log);
      return Promise.resolve(log);
    },
    listLogs: (_userId, routineId) =>
      Promise.resolve(
        rows.some((row) => row.id === routineId)
          ? logs.filter((log) => log.routineId === routineId)
          : null,
      ),
    startTimer: (_userId, routineId, today) => {
      const routine = rows.find((row) => row.id === routineId);
      if (!routine) return Promise.resolve(null);
      if (routine.timerStartedAt === null) {
        routine.timerStartedAt = new Date().toISOString();
      }
      return Promise.resolve({
        ...routine,
        progress: progress(routine, today),
      });
    },
    stopTimer: (_userId, routineId, today) => {
      const routine = rows.find((row) => row.id === routineId);
      if (!routine) return Promise.resolve(null);
      if (routine.timerStartedAt !== null) {
        const now = new Date();
        const minutes = timerElapsedMinutes(
          new Date(routine.timerStartedAt),
          now,
        );
        routine.timerStartedAt = null;
        if (minutes > 0) {
          logs.push({
            id: nextId(logs),
            routineId,
            date: today,
            amount: minutes,
            note: null,
            createdAt: now.toISOString(),
          });
        }
      }
      return Promise.resolve({
        ...routine,
        progress: progress(routine, today),
      });
    },
  };
}

export function memoryScheduledTaskStore(): ScheduledTaskStore {
  const rows: ScheduledTask[] = [];
  const completions: ScheduledTaskCompletion[] = [];

  function ensureReview(): void {
    if (rows.some((row) => row.builtIn)) {
      return;
    }
    rows.push({
      id: nextId(rows),
      title: "Review",
      notes: null,
      cadenceEvery: 1,
      cadencePeriod: "week",
      builtIn: true,
      progress: {
        periodStart: NOW.slice(0, 10),
        periodEnd: NOW.slice(0, 10),
        completed: false,
        due: true,
        lastCompletedDate: null,
        overduePercent: 100,
      },
      createdAt: NOW,
      updatedAt: NOW,
    });
  }

  function progress(
    row: ScheduledTask,
    today: string,
  ): ScheduledTask["progress"] {
    const range = cadenceRange(today, row.cadencePeriod, row.cadenceEvery);
    const taskCompletions = completions.filter(
      (completion) => completion.scheduledTaskId === row.id,
    );
    const lastCompletedDate = taskCompletions.reduce<string | null>(
      (latest, completion) =>
        latest === null || completion.date > latest ? completion.date : latest,
      null,
    );
    const completed = taskCompletions.some(
      (completion) =>
        completion.date >= range.start && completion.date <= range.end,
    );
    return {
      periodStart: range.start,
      periodEnd: range.end,
      completed,
      due: !completed,
      lastCompletedDate,
      overduePercent: overduePercent(
        lastCompletedDate,
        today,
        row.cadencePeriod,
        row.cadenceEvery,
        row.createdAt.slice(0, 10),
      ),
    };
  }

  return {
    list: (_userId, today) => {
      ensureReview();
      return Promise.resolve(
        rows.map((row) => ({ ...row, progress: progress(row, today) })),
      );
    },
    create: (_userId, input: ScheduledTaskCreate, today) => {
      const task: ScheduledTask = {
        id: nextId(rows),
        title: input.title,
        notes: input.notes ?? null,
        cadenceEvery: input.cadenceEvery,
        cadencePeriod: input.cadencePeriod,
        builtIn: false,
        progress: {
          periodStart: today,
          periodEnd: today,
          completed: false,
          due: true,
          lastCompletedDate: null,
          overduePercent: 100,
        },
        createdAt: NOW,
        updatedAt: NOW,
      };
      rows.push(task);
      return Promise.resolve({ ...task, progress: progress(task, today) });
    },
    update: (_userId, id, input: ScheduledTaskUpdate, today) => {
      const task = rows.find((row) => row.id === id);
      if (!task) return Promise.resolve(null);
      if (input.title !== undefined) task.title = input.title;
      if (input.notes !== undefined) task.notes = input.notes;
      if (input.cadenceEvery !== undefined) {
        task.cadenceEvery = input.cadenceEvery;
      }
      if (input.cadencePeriod !== undefined) {
        task.cadencePeriod = input.cadencePeriod;
      }
      return Promise.resolve({ ...task, progress: progress(task, today) });
    },
    remove: (_userId, id) => {
      const index = rows.findIndex((row) => row.id === id);
      if (index === -1) return Promise.resolve("not_found");
      if (rows[index]?.builtIn) return Promise.resolve("protected");
      rows.splice(index, 1);
      return Promise.resolve("deleted");
    },
    addCompletion: (
      _userId,
      scheduledTaskId,
      input: ScheduledTaskCompletionCreate,
      today,
    ) => {
      const task = rows.find((row) => row.id === scheduledTaskId);
      if (!task) return Promise.resolve(null);
      const completion: ScheduledTaskCompletion = {
        id: nextId(completions),
        scheduledTaskId,
        date: input.date ?? today,
        createdAt: NOW,
      };
      completions.push(completion);
      return Promise.resolve(completion);
    },
  };
}

export function validDate(value: string): string {
  return dateSchema.parse(value);
}
