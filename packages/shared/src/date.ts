import { z } from "zod";

/** A calendar date in `YYYY-MM-DD` form. */
export const dateSchema = z
  .string()
  .regex(/^\d{4}-\d{2}-\d{2}$/, "Expected a YYYY-MM-DD date");

export type DateKey = z.infer<typeof dateSchema>;

/** A routine's cadence period. */
export type Period = "day" | "week" | "month";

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

/**
 * The calendar range a routine period covers around `date`:
 * the day itself, the Monday–Sunday week, or the calendar month.
 */
export function periodRange(date: string, period: Period): PeriodRange {
  switch (period) {
    case "day":
      return { start: date, end: date };
    case "week": {
      const start = startOfWeek(date);
      return { start, end: addDays(start, 6) };
    }
    case "month": {
      const start = `${date.slice(0, 7)}-01`;
      const year = Number(date.slice(0, 4));
      const month = Number(date.slice(5, 7));
      // Day 0 of the next month is the last day of this one.
      const end = new Date(Date.UTC(year, month, 0)).toISOString().slice(0, 10);
      return { start, end };
    }
  }
}
