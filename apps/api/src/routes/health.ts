import { healthSchema } from "@relentless-groove/shared";
import { Hono } from "hono";

export const health = new Hono().get("/", (c) => {
  const payload = healthSchema.parse({
    status: "ok",
    service: "relentless-groove-api",
    version: "0.1.0",
    timestamp: new Date().toISOString(),
  });
  return c.json(payload);
});
