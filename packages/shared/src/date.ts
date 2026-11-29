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

/** Returns the Monday of the week containing `date`. */
function startOfWeek(date: string): string {
  const parsed = new Date(`${date}T00:00:00Z`);
  const weekday = parsed.getUTCDay(); // 0 = Sunday, 1 = Monday, …
  const offset = weekday === 0 ? -6 : 1 - weekday;
  parsed.setUTCDate(parsed.getUTCDate() + offset);
  return parsed.toISOString().slice(0, 10);
}

/** The first date of the period that contains `date`. */
function periodStart(date: string, period: Period): string {
  switch (period) {
    case "day":
      return date;
    case "week":
      return startOfWeek(date);
    case "month":
      return `${date.slice(0, 7)}-01`;
    case "year":
      return `${date.slice(0, 4)}-01-01`;
  }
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

/** Whole periods from `start` to `date`, both of which are period starts. */
function periodsBetween(start: string, date: string, period: Period): number {
  const from = new Date(`${start}T00:00:00Z`);
  const to = new Date(`${date}T00:00:00Z`);
  const days = Math.round(
    (to.getTime() - from.getTime()) / (24 * 60 * 60 * 1000),
  );
  switch (period) {
    case "day":
      return days;
    case "week":
      return Math.floor(days / 7);
    case "month":
      return (
        (to.getUTCFullYear() - from.getUTCFullYear()) * 12 +
        (to.getUTCMonth() - from.getUTCMonth())
      );
    case "year":
      return to.getUTCFullYear() - from.getUTCFullYear();
  }
}

/**
 * The calendar range of a routine's cadence window around `date`. A window
 * spans `every` periods, counted from the period containing `cadenceStart`, so
 * "every 2 weeks" is a two-week block rather than every other week.
 */
export function cadenceRange(
  date: string,
  period: Period,
  every: number,
  cadenceStart: string,
): PeriodRange {
  const step = Math.max(1, Math.trunc(every));
  const anchor = periodStart(cadenceStart, period);
  const current = periodStart(date, period);
  const block = Math.floor(periodsBetween(anchor, current, period) / step);
  const start = addPeriods(anchor, block * step, period);
  const end = addDays(addPeriods(start, step, period), -1);
  return { start, end };
}
