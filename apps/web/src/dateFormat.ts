/**
 * English date labels shared by the web app. A stored `YYYY-MM-DD` key is
 * parsed and formatted in UTC, so a date never shifts a day for a user west of
 * Greenwich.
 */

const DATE_LOCALE = "en-US";

const SHORT_MONTH = new Intl.DateTimeFormat(DATE_LOCALE, {
  month: "short",
  timeZone: "UTC",
});

const DATE_KEY = /^(\d{4})-(\d{2})-(\d{2})$/;

/** A day and short month for a `YYYY-MM-DD` key, such as `1 Jan`. */
export function formatDayMonth(key: string): string {
  const match = DATE_KEY.exec(key);
  if (match?.[1] === undefined || match[2] === undefined) {
    return key;
  }
  const month = Number(match[2]);
  if (month < 1 || month > 12) {
    return key;
  }
  const value = new Date(Date.UTC(Number(match[1]), month - 1, 1));
  return `${Number(match[3])} ${SHORT_MONTH.format(value)}`;
}

/** A day, short month and year for a `YYYY-MM-DD` key, such as `1 Jan 2026`. */
export function formatDayMonthYear(key: string): string {
  const [year] = key.split("-");
  const day = formatDayMonth(key);
  return year === undefined ? day : `${day} ${year}`;
}
