import { describe, expect, it } from "bun:test";
import {
  API_CONTRACT_VERSION,
  areaCreateSchema,
  currentUserSchema,
  dashboardSchema,
  dateSchema,
  healthSchema,
  idParamSchema,
  periodRange,
  projectCreateSchema,
  routineCreateSchema,
  taskCreateSchema,
  taskStatusSchema,
  zonedDateTime,
  type UserIdentity,
} from "./index.js";

describe("package barrel", () => {
  it("re-exports the shared runtime surface", () => {
    const surface = [
      API_CONTRACT_VERSION,
      areaCreateSchema,
      currentUserSchema,
      dashboardSchema,
      dateSchema,
      idParamSchema,
      periodRange,
      projectCreateSchema,
      routineCreateSchema,
      taskCreateSchema,
      taskStatusSchema,
      zonedDateTime,
    ];

    for (const symbol of surface) {
      expect(symbol).toBeDefined();
    }
  });

  it("re-exports the identity type", () => {
    const identity: UserIdentity = { sub: "auth0|person-123" };
    expect(currentUserSchema.parse({ ...identity, role: "member" }).sub).toBe(
      "auth0|person-123",
    );
  });
});

describe("healthSchema", () => {
  it("accepts a valid health payload", () => {
    const parsed = healthSchema.parse({
      status: "ok",
      service: "api",
      version: "0.1.0",
      timestamp: new Date().toISOString(),
    });
    expect(parsed.status).toBe("ok");
  });

  it("rejects an invalid status", () => {
    expect(() => healthSchema.parse({ status: "down" })).toThrow();
  });
});
