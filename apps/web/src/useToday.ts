import { zonedDateTime } from "@relentless-groove/shared";
import { resolveTimeZone } from "./timeZone";

/** The user's calendar date in an IANA zone, or UTC for an unknown zone. */
function todayInZone(timeZone?: string | null, now: Date = new Date()): string {
  return zonedDateTime(now, timeZone).date;
}

/** The user's current local date, with their saved zone applied. */
export function localToday(timeZone?: string | null): string {
  return todayInZone(resolveTimeZone(timeZone));
}

/** The user's current local date and `HH:MM` wall-clock time. */
export function localNow(
  timeZone?: string | null,
  now: Date = new Date(),
): { date: string; time: string } {
  const zoned = zonedDateTime(now, resolveTimeZone(timeZone));
  return {
    date: zoned.date,
    time: `${String(zoned.hour).padStart(2, "0")}:${String(zoned.minute).padStart(2, "0")}`,
  };
}
