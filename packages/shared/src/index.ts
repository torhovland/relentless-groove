import { z } from "zod";

/**
 * The shared package barrel. Every module is re-exported wholesale, so a new
 * shared symbol needs no edit here. Two modules must never export the same
 * name.
 */

/** A simple heartbeat response, used for health checks. */
export const healthSchema = z.object({
  status: z.literal("ok"),
  service: z.string(),
  version: z.string(),
  timestamp: z.string().datetime(),
});

export type Health = z.infer<typeof healthSchema>;

export * from "./apiError.js";
export * from "./apiVersion.js";
export * from "./date.js";
export * from "./gtd.js";
export * from "./params.js";
export * from "./user.js";
export * from "./wallClock.js";
