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
