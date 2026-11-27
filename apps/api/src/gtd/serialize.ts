import {
  periodRange,
  type Area,
  type Project,
  type Routine,
  type RoutineLog,
  type RoutineProgress,
  type Task,
} from "@relentless-groove/shared";
import type {
  AreaRow,
  ProjectRow,
  RoutineLogRow,
  RoutineRow,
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
    projectId: row.projectId,
    areaId: row.areaId,
    dueDate: row.dueDate,
    scheduledDate: row.scheduledDate,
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

/**
 * Sums a routine's logs in the period around `today` and decides whether the
 * cadence is met. Pure so both the dashboard and the routines page get the same
 * answer and the rule can be tested without a database.
 */
function routineProgress(
  routine: Pick<RoutineRow, "cadenceAmount" | "cadencePeriod">,
  logs: ReadonlyArray<Pick<RoutineLogRow, "date" | "amount">>,
  today: string,
): RoutineProgress {
  const range = periodRange(today, routine.cadencePeriod);
  const amount = logs
    .filter((log) => log.date >= range.start && log.date <= range.end)
    .reduce((total, log) => total + log.amount, 0);
  const complete = amount >= routine.cadenceAmount;

  return {
    periodStart: range.start,
    periodEnd: range.end,
    amount: Math.round(amount * 100) / 100,
    target: routine.cadenceAmount,
    complete,
    due: !complete,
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
    cadencePeriod: row.cadencePeriod,
    areaId: row.areaId,
    projectId: row.projectId,
    active: row.active,
    progress: routineProgress(row, logs, today),
    createdAt: row.createdAt.toISOString(),
    updatedAt: row.updatedAt.toISOString(),
  };
}
