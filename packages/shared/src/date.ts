import { z } from "zod";

/** A calendar date in `YYYY-MM-DD` form. */
export const dateSchema = z
  .string()
  .regex(/^\d{4}-\d{2}-\d{2}$/, "Expected a YYYY-MM-DD date");

export type DateKey = z.infer<typeof dateSchema>;

/** A routine's cadence period. */
export type Period = "day" | "week" | "month" | "year";

/** The first and last calendar date of a routine period. */
export interface PeriodRange {
  start: string;
  end: string;
}

/** Adds `days` (which may be negative) in UTC, independent of the caller's zone. */
function addDays(date: string, days: number): string {
  const parsed = new Date(`${date}T00:00:00Z`);
  parsed.setUTCDate(parsed.getUTCDate() + days);
  return parsed.toISOString().slice(0, 10);
}

/** Moves `date` by `count` whole periods in UTC. */
function addPeriods(date: string, count: number, period: Period): string {
  const parsed = new Date(`${date}T00:00:00Z`);
  switch (period) {
    case "day":
      parsed.setUTCDate(parsed.getUTCDate() + count);
      break;
    case "week":
      parsed.setUTCDate(parsed.getUTCDate() + count * 7);
      break;
    case "month":
      parsed.setUTCMonth(parsed.getUTCMonth() + count);
      break;
    case "year":
      parsed.setUTCFullYear(parsed.getUTCFullYear() + count);
      break;
  }
  return parsed.toISOString().slice(0, 10);
}

/**
 * The rolling window of `every` periods that ends on `date`, inclusive. A
 * weekly routine on 29 November covers the seven days ending that day, a
 * monthly routine the month ending that day, and a yearly routine the year
 * ending that day. The window is anchored to the date being measured, not to
 * the calendar period that contains it.
 */
export function cadenceRange(
  date: string,
  period: Period,
  every: number,
): PeriodRange {
  const step = Math.max(1, Math.trunc(every));
  const end = date;
  const start = addDays(addPeriods(end, -step, period), 1);
  return { start, end };
}

/** Whole calendar days from `start` to `end`, both read as UTC dates. */
export function daysBetween(start: string, end: string): number {
  const startTime = Date.parse(`${start}T00:00:00Z`);
  const endTime = Date.parse(`${end}T00:00:00Z`);
  return Math.round((endTime - startTime) / (24 * 60 * 60 * 1000));
}

/**
 * How overdue a recurring commitment is when its current rolling window has no
 * activity. One full window without activity is 100%; three weekly windows are
 * 300%. A commitment with no activity ever is treated as one full window
 * overdue so it is due immediately and ranks by its age after that.
 */
export function overduePercent(
  lastActivityDate: string | null,
  today: string,
  period: Period,
  every: number,
  startDate: string | null = null,
): number {
  const range = cadenceRange(today, period, every);
  const windowDays = Math.max(1, daysBetween(range.start, range.end) + 1);
  const baseline = lastActivityDate ?? startDate;
  const elapsedDays =
    baseline === null ? windowDays : Math.max(0, daysBetween(baseline, today));
  return Math.max(100, Math.round((elapsedDays / windowDays) * 100));
}
