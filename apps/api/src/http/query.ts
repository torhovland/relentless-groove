import { dateSchema } from "@relentless-groove/shared";
import { z } from "zod";

/**
 * A route's optional local date in `YYYY-MM-DD` form. The web app sends its
 * own "today" so a routine period is judged in the user's calendar rather than
 * the server's.
 */
export const dateQuerySchema = z.object({
  date: dateSchema.optional(),
});

/** The date a request means, falling back to the server's UTC date. */
export function requestedDate(value: string | undefined): string {
  return value ?? new Date().toISOString().slice(0, 10);
}
