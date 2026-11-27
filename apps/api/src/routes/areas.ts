import {
  areaCreateSchema,
  areaUpdateSchema,
  idParamSchema,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { getUser } from "../auth/middleware.js";
import type { AreaStore } from "../gtd/stores.js";
import { notFound } from "../http/errors.js";
import { zValidator } from "../http/validation.js";

/** The areas of focus behind the GTD lists. */
export function createAreasRoute(store: AreaStore): Hono {
  return new Hono()
    .get("/", async (c) => c.json({ areas: await store.list(getUser(c).id) }))
    .post("/", zValidator("json", areaCreateSchema), async (c) =>
      c.json(await store.create(getUser(c).id, c.req.valid("json")), 201),
    )
    .patch(
      "/:id",
      zValidator("param", idParamSchema),
      zValidator("json", areaUpdateSchema),
      async (c) => {
        const { id } = c.req.valid("param");
        const area = await store.update(getUser(c).id, id, c.req.valid("json"));
        if (area === null) {
          return notFound(c, "Area not found");
        }
        return c.json(area);
      },
    )
    .delete("/:id", zValidator("param", idParamSchema), async (c) => {
      const { id } = c.req.valid("param");
      return (await store.remove(getUser(c).id, id))
        ? c.json({ deleted: true })
        : notFound(c, "Area not found");
    });
}
