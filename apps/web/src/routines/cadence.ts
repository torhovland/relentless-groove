import type { Routine } from "@relentless-groove/shared";

const PERIOD_PLURAL: Record<Routine["cadencePeriod"], string> = {
  day: "days",
  week: "weeks",
  month: "months",
  year: "years",
};

/** A routine's cadence in words, such as "30 minutes every 2 weeks". */
export function cadenceLabel(routine: Routine): string {
  const period =
    routine.cadenceEvery === 1
      ? routine.cadencePeriod
      : `${routine.cadenceEvery} ${PERIOD_PLURAL[routine.cadencePeriod]}`;
  return `${routine.cadenceAmount} ${routine.cadenceUnit} every ${period}`;
}

/** The most unfulfilled routine first, which is what the routine views ask. */
export function sortByUnfulfilled(routines: readonly Routine[]): Routine[] {
  return [...routines].sort(
    (left, right) =>
      right.progress.remaining - left.progress.remaining ||
      left.title.localeCompare(right.title),
  );
}

/** How much of the current cadence target is still missing. */
export function unfulfilledLabel(routine: Routine): string {
  if (routine.progress.complete) {
    return `Done this ${routine.cadencePeriod}`;
  }
  return `${routine.progress.remaining} ${routine.cadenceUnit} unfulfilled`;
}
