import {
  dateSchema,
  idParamSchema,
  routineCreateSchema,
  routineLogCreateSchema,
  routineUpdateSchema,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { z } from "zod";
import { getUser } from "../auth/middleware.js";
import type { RoutineStore } from "../gtd/stores.js";
import { notFound } from "../http/errors.js";
import { dateQuerySchema, requestedDate } from "../http/query.js";
import { zValidator } from "../http/validation.js";

const logQuerySchema = z.object({ date: dateSchema.optional() });

/** Routines worked on with a given frequency, and their effort logs. */
export function createRoutinesRoute(store: RoutineStore): Hono {
  return new Hono()
    .get("/", zValidator("query", dateQuerySchema), async (c) => {
      const today = requestedDate(c.req.valid("query").date);
      return c.json({ routines: await store.list(getUser(c).id, today) });
    })
    .post(
      "/",
      zValidator("query", dateQuerySchema),
      zValidator("json", routineCreateSchema),
      async (c) => {
        const today = requestedDate(c.req.valid("query").date);
        const routine = await store.create(
          getUser(c).id,
          c.req.valid("json"),
          today,
        );
        return c.json(routine, 201);
      },
    )
    .patch(
      "/:id",
      zValidator("param", idParamSchema),
      zValidator("query", dateQuerySchema),
      zValidator("json", routineUpdateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const routine = await store.update(
          getUser(c).id,
          id,
          c.req.valid("json"),
          today,
        );
        if (routine === null) {
          return notFound(c, "Routine not found");
        }
        return c.json(routine);
      },
    )
    .delete("/:id", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      return (await store.remove(getUser(c).id, id))
        ? c.json({ deleted: true })
        : notFound(c, "Routine not found");
    })
    .post(
      "/:id/logs",
      zValidator("param", idParamSchema),
      zValidator("query", logQuerySchema),
      zValidator("json", routineLogCreateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const log = await store.addLog(
          getUser(c).id,
          id,
          c.req.valid("json"),
          today,
        );
        if (log === null) {
          return notFound(c, "Routine not found");
        }
        return c.json(log);
      },
    )
    .get("/:id/logs", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      const logs = await store.listLogs(getUser(c).id, id);
      return logs === null
        ? notFound(c, "Routine not found")
        : c.json({ logs });
    })
    .post(
      "/:id/timer/start",
      zValidator("param", idParamSchema),
      zValidator("query", dateQuerySchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const routine = await store.startTimer(getUser(c).id, id, today);
        return routine === null
          ? notFound(c, "Routine not found")
          : c.json(routine);
      },
    )
    .post(
      "/:id/timer/stop",
      zValidator("param", idParamSchema),
      zValidator("query", dateQuerySchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const routine = await store.stopTimer(getUser(c).id, id, today);
        return routine === null
          ? notFound(c, "Routine not found")
          : c.json(routine);
      },
    );
}
