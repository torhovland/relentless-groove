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
