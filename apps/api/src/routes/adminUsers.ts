import { adminUserListSchema } from "@relentless-groove/shared";
import { Hono } from "hono";
import type { UserStore } from "../users/store.js";

/** Admin-only account list. */
export function createAdminUsersRoute(users: UserStore): Hono {
  return new Hono().get("/", async (c) => {
    const rows = await users.listUsers();
    return c.json(
      adminUserListSchema.parse({
        users: rows.map((user) => ({
          id: user.id,
          role: user.role,
          timezone: user.timezone,
          createdAt: user.createdAt.toISOString(),
        })),
      }),
    );
  });
}
