import {
  dateSchema,
  idParamSchema,
  scheduledTaskCompletionCreateSchema,
  scheduledTaskCreateSchema,
  scheduledTaskUpdateSchema,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { z } from "zod";
import { getUser } from "../auth/middleware.js";
import type { ScheduledTaskStore } from "../gtd/stores.js";
import { forbidden, notFound } from "../http/errors.js";
import { dateQuerySchema, requestedDate } from "../http/query.js";
import { zValidator } from "../http/validation.js";

const completionQuerySchema = z.object({ date: dateSchema.optional() });

/** Tasks done once every cadence, and their completion dates. */
export function createScheduledTasksRoute(store: ScheduledTaskStore): Hono {
  return new Hono()
    .get("/", zValidator("query", dateQuerySchema), async (c) => {
      const today = requestedDate(c.req.valid("query").date);
      return c.json({
        scheduledTasks: await store.list(getUser(c).id, today),
      });
    })
    .post(
      "/",
      zValidator("query", dateQuerySchema),
      zValidator("json", scheduledTaskCreateSchema),
      async (c) => {
        const today = requestedDate(c.req.valid("query").date);
        const task = await store.create(
          getUser(c).id,
          c.req.valid("json"),
          today,
        );
        return c.json(task, 201);
      },
    )
    .patch(
      "/:id",
      zValidator("param", idParamSchema),
      zValidator("query", dateQuerySchema),
      zValidator("json", scheduledTaskUpdateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const task = await store.update(
          getUser(c).id,
          id,
          c.req.valid("json"),
          today,
        );
        if (task === null) {
          return notFound(c, "Scheduled task not found");
        }
        return c.json(task);
      },
    )
    .delete("/:id", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      const result = await store.remove(getUser(c).id, id);
      if (result === "not_found") {
        return notFound(c, "Scheduled task not found");
      }
      if (result === "protected") {
        return forbidden(c, "The review task cannot be deleted");
      }
      return c.json({ deleted: true });
    })
    .post(
      "/:id/completions",
      zValidator("param", idParamSchema),
      zValidator("query", completionQuerySchema),
      zValidator("json", scheduledTaskCompletionCreateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const today = requestedDate(c.req.valid("query").date);
        const completion = await store.addCompletion(
          getUser(c).id,
          id,
          c.req.valid("json"),
          today,
        );
        if (completion === null) {
          return notFound(c, "Scheduled task not found");
        }
        return c.json(completion, 201);
      },
    );
}
