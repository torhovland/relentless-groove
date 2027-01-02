/**
 * Elapsed minutes a stopped routine timer should log, rounded to hundredths of
 * a minute to match the effort form's precision. Never negative, even if a
 * stored start appears slightly in the future.
 */
export function timerElapsedMinutes(startedAt: Date, now: Date): number {
  const elapsed = Math.max(0, now.getTime() - startedAt.getTime());
  return Math.round((elapsed / 60_000) * 100) / 100;
}
