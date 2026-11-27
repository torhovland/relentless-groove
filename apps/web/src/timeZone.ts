/**
 * Helpers for the user's display time zone. The stored setting is an IANA zone
 * (for example `Europe/Oslo`); a missing or unknown value falls back to the
 * device's zone.
 */

import { zonedDateTime } from "@relentless-groove/shared";

/** The device's IANA time zone, or UTC when the runtime cannot report one. */
function browserTimeZone(): string {
  try {
    return Intl.DateTimeFormat().resolvedOptions().timeZone || "UTC";
  } catch {
    return "UTC";
  }
}

/** Resolves a stored setting into a usable IANA zone. */
export function resolveTimeZone(setting?: string | null): string {
  if (!setting) {
    return browserTimeZone();
  }
  try {
    new Intl.DateTimeFormat("en-US", { timeZone: setting });
    return setting;
  } catch {
    return browserTimeZone();
  }
}

/** A date and time for a `Date`, used when the zone is already resolved. */
export function formatNow(timeZone: string): string {
  const { date, hour, minute } = zonedDateTime(new Date(), timeZone);
  return `${date} ${String(hour).padStart(2, "0")}:${String(minute).padStart(2, "0")}`;
}
