import {
  idParamSchema,
  taskCreateSchema,
  taskStatusSchema,
  taskUpdateSchema,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { z } from "zod";
import { getUser } from "../auth/middleware.js";
import type { TaskStore } from "../gtd/stores.js";
import { notFound } from "../http/errors.js";
import { zValidator } from "../http/validation.js";

const listQuerySchema = z.object({
  status: taskStatusSchema.optional(),
  projectId: z.coerce.number().int().positive().optional(),
  areaId: z.coerce.number().int().positive().optional(),
});

/** Capture, clarify and complete tasks. */
export function createTasksRoute(store: TaskStore): Hono {
  return new Hono()
    .get("/", zValidator("query", listQuerySchema), async (c) =>
      c.json({
        tasks: await store.list(getUser(c).id, c.req.valid("query")),
      }),
    )
    .post("/", zValidator("json", taskCreateSchema), async (c) =>
      c.json(await store.create(getUser(c).id, c.req.valid("json")), 201),
    )
    .patch(
      "/:id",
      zValidator("param", idParamSchema),
      zValidator("json", taskUpdateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const task = await store.update(getUser(c).id, id, c.req.valid("json"));
        if (task === null) {
          return notFound(c, "Task not found");
        }
        return c.json(task);
      },
    )
    .delete("/:id", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      return (await store.remove(getUser(c).id, id))
        ? c.json({ deleted: true })
        : notFound(c, "Task not found");
    });
}
