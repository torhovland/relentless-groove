import {
  daysBetween,
  type Routine,
  type ScheduledTask,
} from "@relentless-groove/shared";

const PERIOD_PLURAL: Record<Routine["cadencePeriod"], string> = {
  day: "days",
  week: "weeks",
  month: "months",
  year: "years",
};

/** A number and its noun, with the singular when the value is one. */
function counted(value: number, noun: string): string {
  return `${value} ${noun}${value === 1 ? "" : "s"}`;
}

/**
 * A routine amount in words. A fractional minute is shown as whole minutes
 * and seconds, so 20.5 reads "20 minutes 30 seconds" rather than "20.5".
 */
export function amountLabel(
  amount: number,
  unit: Routine["cadenceUnit"],
): string {
  if (unit !== "minutes") {
    return `${amount} ${unit}`;
  }
  const totalSeconds = Math.round(amount * 60);
  const minutes = Math.floor(totalSeconds / 60);
  const seconds = totalSeconds % 60;
  if (totalSeconds === 0) {
    return counted(0, "minute");
  }
  if (minutes === 0) {
    return counted(seconds, "second");
  }
  if (seconds === 0) {
    return counted(minutes, "minute");
  }
  return `${counted(minutes, "minute")} ${counted(seconds, "second")}`;
}

function everyLabel(every: number, period: Routine["cadencePeriod"]): string {
  return every === 1 ? period : `${every} ${PERIOD_PLURAL[period]}`;
}

/** A routine's cadence in words, such as "30 minutes every 2 weeks". */
export function cadenceLabel(routine: Routine): string {
  return `${amountLabel(routine.cadenceAmount, routine.cadenceUnit)} every ${everyLabel(routine.cadenceEvery, routine.cadencePeriod)}`;
}

/** A scheduled task's cadence in words, such as "Once every 2 weeks". */
export function scheduledTaskCadenceLabel(task: ScheduledTask): string {
  return `Once every ${everyLabel(task.cadenceEvery, task.cadencePeriod)}`;
}

/** The share of the target still missing, independent of the unit. */
function unfulfilledShare(routine: Routine): number {
  return routine.progress.remaining / routine.progress.target;
}

/** How long the rolling window is, used to break an equal share. */
function windowLength(progress: {
  periodStart: string;
  periodEnd: string;
}): number {
  return (
    Date.parse(`${progress.periodEnd}T00:00:00Z`) -
    Date.parse(`${progress.periodStart}T00:00:00Z`)
  );
}

/**
 * The priority percentage: how much of the target is missing when there is
 * activity this period, otherwise how overdue the routine is. A fulfilled
 * routine sorts last with -1.
 */
function routinePriority(routine: Routine): number {
  if (routine.progress.complete) {
    return -1;
  }
  if (routine.progress.amount > 0) {
    return unfulfilledShare(routine) * 100;
  }
  return routine.progress.overduePercent;
}

function scheduledTaskPriority(task: ScheduledTask): number {
  return task.progress.completed ? -1 : task.progress.overduePercent;
}

interface PriorityKey {
  priority: number;
  window: number;
  title: string;
}

function byPriority(left: PriorityKey, right: PriorityKey): number {
  return (
    right.priority - left.priority ||
    right.window - left.window ||
    left.title.localeCompare(right.title)
  );
}

function routineKey(routine: Routine): PriorityKey {
  return {
    priority: routinePriority(routine),
    window: windowLength(routine.progress),
    title: routine.title,
  };
}

function scheduledTaskKey(task: ScheduledTask): PriorityKey {
  return {
    priority: scheduledTaskPriority(task),
    window: windowLength(task.progress),
    title: task.title,
  };
}

/**
 * The most unfulfilled routine first. The share of the target still missing
 * decides while there is activity, otherwise the overdue percentage does. When
 * two routines are equally unfulfilled, the longer rolling window comes first.
 */
export function sortByUnfulfilled(routines: readonly Routine[]): Routine[] {
  return [...routines].sort((left, right) =>
    byPriority(routineKey(left), routineKey(right)),
  );
}

/** The most overdue scheduled task first, with completed tasks last. */
export function sortScheduledTasks(
  tasks: readonly ScheduledTask[],
): ScheduledTask[] {
  return [...tasks].sort((left, right) =>
    byPriority(scheduledTaskKey(left), scheduledTaskKey(right)),
  );
}

/** One piece of recurring work shown together in the Next actions panel. */
export type RecurringWork =
  | { kind: "routine"; routine: Routine }
  | { kind: "scheduledTask"; scheduledTask: ScheduledTask };

function recurringKey(item: RecurringWork): PriorityKey {
  return item.kind === "routine"
    ? routineKey(item.routine)
    : scheduledTaskKey(item.scheduledTask);
}

/**
 * Routines and scheduled tasks in one priority order: a scheduled task or
 * routine that is 319% overdue outranks one with a 50% unfulfilled target.
 */
export function sortRecurringWork(
  items: readonly RecurringWork[],
): RecurringWork[] {
  return [...items].sort((left, right) =>
    byPriority(recurringKey(left), recurringKey(right)),
  );
}

/** How much of the rolling window's target is still missing or overdue. */
export function unfulfilledLabel(routine: Routine): string {
  if (routine.progress.complete) {
    const percent = Math.round(
      (routine.progress.amount / routine.progress.target) * 100,
    );
    return `${percent}% fulfilled`;
  }
  if (routine.progress.amount > 0) {
    const percent = Math.min(99, Math.round(unfulfilledShare(routine) * 100));
    return `${amountLabel(routine.progress.remaining, routine.cadenceUnit)} unfulfilled (${percent}%)`;
  }
  return `${routine.progress.overduePercent}% overdue`;
}

function doneLabel(date: string, today: string): string {
  const days = Math.max(0, daysBetween(date, today));
  if (days === 0) {
    return "Done today";
  }
  if (days === 1) {
    return "Done yesterday";
  }
  return `Done ${days} days ago`;
}

/** "319% overdue" until it is done, then how long ago the last completion was. */
export function scheduledTaskStatusLabel(
  task: ScheduledTask,
  today: string,
): string {
  if (task.progress.completed && task.progress.lastCompletedDate !== null) {
    return doneLabel(task.progress.lastCompletedDate, today);
  }
  return `${task.progress.overduePercent}% overdue`;
}
