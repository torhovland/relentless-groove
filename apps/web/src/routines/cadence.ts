import type { Routine } from "@relentless-groove/shared";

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

/** A routine's cadence in words, such as "30 minutes every 2 weeks". */
export function cadenceLabel(routine: Routine): string {
  const period =
    routine.cadenceEvery === 1
      ? routine.cadencePeriod
      : `${routine.cadenceEvery} ${PERIOD_PLURAL[routine.cadencePeriod]}`;
  return `${amountLabel(routine.cadenceAmount, routine.cadenceUnit)} every ${period}`;
}

/** The share of the target still missing, independent of the unit. */
function unfulfilledShare(routine: Routine): number {
  return routine.progress.remaining / routine.progress.target;
}

function windowLength(routine: Routine): number {
  const start = Date.parse(`${routine.progress.periodStart}T00:00:00Z`);
  const end = Date.parse(`${routine.progress.periodEnd}T00:00:00Z`);
  return end - start;
}

/**
 * The most unfulfilled routine first. The share of the target still missing
 * decides, so units are comparable. When two routines are equally unfulfilled,
 * the longer rolling window comes first: 15 of 30 minutes over a year is less
 * fulfilled than 15 of 30 minutes over a week.
 */
export function sortByUnfulfilled(routines: readonly Routine[]): Routine[] {
  return [...routines].sort(
    (left, right) =>
      unfulfilledShare(right) - unfulfilledShare(left) ||
      windowLength(right) - windowLength(left) ||
      left.title.localeCompare(right.title),
  );
}

/** How much of the rolling window's target is still missing. */
export function unfulfilledLabel(routine: Routine): string {
  if (routine.progress.complete) {
    return `Done this ${routine.cadencePeriod}`;
  }
  const percent = Math.round(unfulfilledShare(routine) * 100);
  return `${amountLabel(routine.progress.remaining, routine.cadenceUnit)} unfulfilled (${percent}%)`;
}
