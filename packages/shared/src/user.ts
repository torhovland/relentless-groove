import { z } from "zod";

/** The authenticated identity the auth provider verified from a token. */
export interface UserIdentity {
  /** The provider's stable subject (`sub` claim). */
  sub: string;
}

/**
 * The role of an account in this environment. The administrator is the account
 * whose auth subject matches `ADMIN_AUTH_SUBJECT`; every other account is a
 * member (ADR 0006).
 */
const userRoleSchema = z.enum(["admin", "member"]);

export type UserRole = z.infer<typeof userRoleSchema>;

/**
 * An IANA time zone such as `Europe/Oslo`. A null setting means "use the
 * device's time zone", which lets a user follow their current location.
 */
const timeZoneSchema = z
  .string()
  .trim()
  .min(1)
  .max(100)
  .refine(isIanaTimeZone, "Unknown time zone");

/**
 * Body of `PATCH /api/me`. The setting is optional so the page can save it
 * without resending the rest, but an empty patch is rejected. Null clears it.
 */
export const userSettingsUpdateSchema = z
  .object({
    timezone: timeZoneSchema.nullable().optional(),
  })
  .refine((value) => value.timezone !== undefined, {
    message: "Provide at least one setting",
    path: ["timezone"],
  });

export type UserSettingsUpdate = z.infer<typeof userSettingsUpdateSchema>;

/** The signed-in user as resolved by the API. */
export const currentUserSchema = z.object({
  sub: z.string(),
  role: userRoleSchema,
  timezone: z.string().nullable().default(null),
});

export type CurrentUser = z.infer<typeof currentUserSchema>;

/** Whether `value` is an IANA time zone name the runtime understands. */
function isIanaTimeZone(value: string): boolean {
  try {
    new Intl.DateTimeFormat("en-US", { timeZone: value });
    return true;
  } catch {
    return false;
  }
}
