import {
  idParamSchema,
  projectCreateSchema,
  projectStatusSchema,
  projectUpdateSchema,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { getUser } from "../auth/middleware.js";
import type { ProjectStore } from "../gtd/stores.js";
import { notFound } from "../http/errors.js";
import { zValidator } from "../http/validation.js";
import { z } from "zod";

const listQuerySchema = z.object({
  status: projectStatusSchema.optional(),
});

/** Projects are outcomes that need more than one action. */
export function createProjectsRoute(store: ProjectStore): Hono {
  return new Hono()
    .get("/", zValidator("query", listQuerySchema), async (c) =>
      c.json({
        projects: await store.list(getUser(c).id, c.req.valid("query").status),
      }),
    )
    .post("/", zValidator("json", projectCreateSchema), async (c) =>
      c.json(await store.create(getUser(c).id, c.req.valid("json")), 201),
    )
    .patch(
      "/:id",
      zValidator("param", idParamSchema),
      zValidator("json", projectUpdateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const project = await store.update(
          getUser(c).id,
          id,
          c.req.valid("json"),
        );
        if (project === null) {
          return notFound(c, "Project not found");
        }
        return c.json(project);
      },
    )
    .delete("/:id", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      return (await store.remove(getUser(c).id, id))
        ? c.json({ deleted: true })
        : notFound(c, "Project not found");
    });
}
