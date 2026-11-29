import type { Task } from "@relentless-groove/shared";

/** The user's local calendar date and wall-clock time. */
export interface WallClock {
  date: string;
  time: string;
}

/** The instant a calendar task was scheduled for, read as a local wall clock. */
function taskInstant(task: Task): number | null {
  if (task.scheduledDate === null || task.scheduledTime === null) {
    return null;
  }
  return Date.parse(`${task.scheduledDate}T${task.scheduledTime}:00Z`);
}

function nowInstant(now: WallClock): number {
  return Date.parse(`${now.date}T${now.time}:00Z`);
}

/** The oldest captured item, which the clarify panel works on first. */
export function oldestInbox(tasks: readonly Task[]): Task | null {
  return (
    [...tasks].sort((left, right) =>
      left.createdAt.localeCompare(right.createdAt),
    )[0] ?? null
  );
}

/**
 * Calendar items whose scheduled wall clock has passed, longest expired first.
 * A task without both a scheduled date and time is not a calendar item.
 */
export function expiredCalendarTasks(
  tasks: readonly Task[],
  now: WallClock,
): Task[] {
  const current = nowInstant(now);
  return tasks
    .filter((task) => {
      const instant = taskInstant(task);
      return instant !== null && instant < current;
    })
    .sort(
      (left, right) => (taskInstant(left) ?? 0) - (taskInstant(right) ?? 0),
    );
}

/** How long ago a calendar item expired, such as "expired 2 days ago". */
export function expiredLabel(task: Task, now: WallClock): string {
  const instant = taskInstant(task);
  if (instant === null) {
    return "";
  }
  const minutes = Math.max(
    0,
    Math.floor((nowInstant(now) - instant) / (60 * 1000)),
  );
  if (minutes < 60) {
    return `expired ${minutes} ${minutes === 1 ? "minute" : "minutes"} ago`;
  }
  const hours = Math.floor(minutes / 60);
  if (hours < 24) {
    return `expired ${hours} ${hours === 1 ? "hour" : "hours"} ago`;
  }
  const days = Math.floor(hours / 24);
  return `expired ${days} ${days === 1 ? "day" : "days"} ago`;
}

/** Fisher–Yates shuffle, with an injectable random source for tests. */
export function shuffled<T>(
  items: readonly T[],
  random: () => number = Math.random,
): T[] {
  const result = [...items];
  for (let index = result.length - 1; index > 0; index -= 1) {
    const swap = Math.floor(random() * (index + 1));
    const value = result[index];
    const other = result[swap];
    if (value !== undefined && other !== undefined) {
      result[index] = other;
      result[swap] = value;
    }
  }
  return result;
}
