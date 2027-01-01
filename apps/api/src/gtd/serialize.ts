import {
  cadenceRange,
  overduePercent,
  type Area,
  type Project,
  type Routine,
  type RoutineLog,
  type RoutineProgress,
  type ScheduledTask,
  type ScheduledTaskCompletion,
  type ScheduledTaskProgress,
  type Task,
} from "@relentless-groove/shared";
import type {
  AreaRow,
  ProjectRow,
  RoutineLogRow,
  RoutineRow,
  ScheduledTaskCompletionRow,
  ScheduledTaskRow,
  TaskRow,
} from "../db/schema.js";

/** Converts a stored row's timestamps to the wire contract's ISO strings. */
export function toArea(row: AreaRow): Area {
  return {
    id: row.id,
    name: row.name,
    description: row.description,
    position: row.position,
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}

export function toProject(row: ProjectRow): Project {
  return {
    id: row.id,
    name: row.name,
    outcome: row.outcome,
    status: row.status,
    areaId: row.areaId,
    dueDate: row.dueDate,
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}

export function toTask(row: TaskRow): Task {
  return {
    id: row.id,
    title: row.title,
    notes: row.notes,
    status: row.status,
    context: row.context,
    contexts: row.contexts,
    delegatedTo: row.delegatedTo,
    projectId: row.projectId,
    areaId: row.areaId,
    dueDate: row.dueDate,
    scheduledDate: row.scheduledDate,
    scheduledTime: row.scheduledTime,
    completedAt: row.completedAt?.toISOString() ?? null,
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}

export function toRoutineLog(row: RoutineLogRow): RoutineLog {
  return {
    id: row.id,
    routineId: row.routineId,
    date: row.date,
    amount: row.amount,
    note: row.note,
    createdAt: row.createdAt.toISOString(),
  };
}

/** The most recent date in a set, or null when it is empty. */
function latestDate(dates: ReadonlyArray<string>): string | null {
  return dates.reduce<string | null>(
    (latest, date) => (latest === null || date > latest ? date : latest),
    null,
  );
}

/**
 * Sums a routine's logs in the rolling window that ends on `today` and decides
 * whether the cadence is met. Pure so both the dashboard and the routines page
 * get the same answer and the rule can be tested without a database.
 */
function routineProgress(
  routine: Pick<
    RoutineRow,
    "cadenceAmount" | "cadenceEvery" | "cadencePeriod" | "createdAt"
  >,
  logs: ReadonlyArray<Pick<RoutineLogRow, "date" | "amount">>,
  today: string,
): RoutineProgress {
  const range = cadenceRange(
    today,
    routine.cadencePeriod,
    routine.cadenceEvery,
  );
  const amount = logs
    .filter((log) => log.date >= range.start && log.date <= range.end)
    .reduce((total, log) => total + log.amount, 0);
  const rounded = Math.round(amount * 100) / 100;
  const complete = rounded >= routine.cadenceAmount;
  const lastActivityDate = latestDate(logs.map((log) => log.date));

  return {
    periodStart: range.start,
    periodEnd: range.end,
    amount: rounded,
    target: routine.cadenceAmount,
    remaining:
      Math.round(Math.max(0, routine.cadenceAmount - rounded) * 100) / 100,
    complete,
    due: !complete,
    lastActivityDate,
    overduePercent: overduePercent(
      lastActivityDate,
      today,
      routine.cadencePeriod,
      routine.cadenceEvery,
      routine.createdAt.toISOString().slice(0, 10),
    ),
  };
}

export function toRoutine(
  row: RoutineRow,
  logs: ReadonlyArray<Pick<RoutineLogRow, "date" | "amount">>,
  today: string,
): Routine {
  return {
    id: row.id,
    title: row.title,
    notes: row.notes,
    cadenceAmount: row.cadenceAmount,
    cadenceUnit: row.cadenceUnit,
    cadenceEvery: row.cadenceEvery,
    cadencePeriod: row.cadencePeriod,
    areaId: row.areaId,
    projectId: row.projectId,
    active: row.active,
    timerStartedAt: row.timerStartedAt?.toISOString() ?? null,
    progress: routineProgress(row, logs, today),
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}

export function toScheduledTaskCompletion(
  row: ScheduledTaskCompletionRow,
): ScheduledTaskCompletion {
  return {
    id: row.id,
    scheduledTaskId: row.scheduledTaskId,
    date: row.date,
    createdAt: row.createdAt.toISOString(),
  };
}

/**
 * Whether a scheduled task was completed in its rolling window, plus how far
 * past a completion it is. Pure so the dashboard, the scheduled tasks page and
 * the tests all apply the same rule.
 */
function scheduledTaskProgress(
  task: Pick<ScheduledTaskRow, "cadenceEvery" | "cadencePeriod" | "createdAt">,
  completions: ReadonlyArray<Pick<ScheduledTaskCompletionRow, "date">>,
  today: string,
): ScheduledTaskProgress {
  const range = cadenceRange(today, task.cadencePeriod, task.cadenceEvery);
  const lastCompletedDate = latestDate(
    completions.map((completion) => completion.date),
  );
  const completed = completions.some(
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
      task.cadencePeriod,
      task.cadenceEvery,
      task.createdAt.toISOString().slice(0, 10),
    ),
  };
}

export function toScheduledTask(
  row: ScheduledTaskRow,
  completions: ReadonlyArray<Pick<ScheduledTaskCompletionRow, "date">>,
  today: string,
): ScheduledTask {
  return {
    id: row.id,
    title: row.title,
    notes: row.notes,
    cadenceEvery: row.cadenceEvery,
    cadencePeriod: row.cadencePeriod,
    builtIn: row.builtIn,
    progress: scheduledTaskProgress(row, completions, today),
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}
