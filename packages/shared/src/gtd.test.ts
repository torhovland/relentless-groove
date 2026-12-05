import { describe, expect, it } from "bun:test";
import {
  areaCreateSchema,
  projectCreateSchema,
  routineCreateSchema,
  routineLogCreateSchema,
  scheduledTaskCompletionCreateSchema,
  scheduledTaskCreateSchema,
  scheduledTaskUpdateSchema,
  taskCreateSchema,
  taskStatusSchema,
  taskUpdateSchema,
} from "./gtd.js";

describe("task schemas", () => {
  it("defaults a captured task to the inbox", () => {
    const parsed = taskCreateSchema.parse({ title: "Call the dentist" });
    expect(parsed.status).toBe("inbox");
  });

  it("accepts every workflow status", () => {
    for (const status of [
      "inbox",
      "next",
      "waiting",
      "someday",
      "done",
    ] as const) {
      expect(taskStatusSchema.parse(status)).toBe(status);
      expect(taskUpdateSchema.parse({ status }).status).toBe(status);
    }
  });

  it("rejects an empty title and an empty update", () => {
    expect(() => taskCreateSchema.parse({ title: "  " })).toThrow();
    expect(() => taskUpdateSchema.parse({})).toThrow();
  });

  it("accepts the clarify outcomes", () => {
    const parsed = taskUpdateSchema.parse({
      status: "waiting",
      delegatedTo: "Kari",
      contexts: ["@Byen", "@Butikken"],
      scheduledDate: "2026-11-29",
      scheduledTime: "08:00",
    });
    expect(parsed).toMatchObject({
      status: "waiting",
      delegatedTo: "Kari",
      contexts: ["@Byen", "@Butikken"],
      scheduledTime: "08:00",
    });
  });

  it("rejects a time outside the clock", () => {
    expect(() => taskUpdateSchema.parse({ scheduledTime: "25:00" })).toThrow();
  });
});

describe("project and area schemas", () => {
  it("defaults a project to active", () => {
    expect(projectCreateSchema.parse({ name: "Move house" }).status).toBe(
      "active",
    );
  });

  it("requires an area name", () => {
    expect(areaCreateSchema.parse({ name: "Health" }).name).toBe("Health");
    expect(() => areaCreateSchema.parse({ name: "" })).toThrow();
  });
});

describe("routine schemas", () => {
  it("represents 30 minutes every week", () => {
    const parsed = routineCreateSchema.parse({
      title: "Study Spanish",
      cadenceAmount: 30,
      cadenceUnit: "minutes",
      cadencePeriod: "week",
    });

    expect(parsed).toMatchObject({
      cadenceAmount: 30,
      cadenceUnit: "minutes",
      cadencePeriod: "week",
    });
  });

  it("defaults the unit, interval and period", () => {
    const parsed = routineCreateSchema.parse({
      title: "Water the plants",
      cadenceAmount: 1,
    });
    expect(parsed.cadenceUnit).toBe("minutes");
    expect(parsed.cadenceEvery).toBe(1);
    expect(parsed.cadencePeriod).toBe("week");
  });

  it("accepts a yearly cadence and an interval", () => {
    const parsed = routineCreateSchema.parse({
      title: "Deep clean the garage",
      cadenceAmount: 120,
      cadenceEvery: 2,
      cadencePeriod: "year",
    });
    expect(parsed.cadenceEvery).toBe(2);
    expect(parsed.cadencePeriod).toBe("year");
  });

  it("rejects a non-positive amount", () => {
    expect(() =>
      routineCreateSchema.parse({ title: "Walk", cadenceAmount: 0 }),
    ).toThrow();
  });

  it("accepts a log with or without a date", () => {
    expect(routineLogCreateSchema.parse({ amount: 15 }).date).toBeUndefined();
    expect(
      routineLogCreateSchema.parse({ amount: 15, date: "2026-11-27" }).date,
    ).toBe("2026-11-27");
  });
});

describe("scheduled task schemas", () => {
  it("represents once every period and defaults the cadence", () => {
    expect(
      scheduledTaskCreateSchema.parse({ title: "Water the plants" }),
    ).toMatchObject({ cadenceEvery: 1, cadencePeriod: "week" });
    expect(
      scheduledTaskCreateSchema.parse({
        title: "Deep clean",
        cadenceEvery: 3,
        cadencePeriod: "month",
      }),
    ).toMatchObject({ cadenceEvery: 3, cadencePeriod: "month" });
  });

  it("rejects an empty update and a non-positive interval", () => {
    expect(() => scheduledTaskUpdateSchema.parse({})).toThrow();
    expect(() =>
      scheduledTaskCreateSchema.parse({
        title: "Water the plants",
        cadenceEvery: 0,
      }),
    ).toThrow();
  });

  it("accepts a completion with or without a date", () => {
    expect(scheduledTaskCompletionCreateSchema.parse({}).date).toBeUndefined();
    expect(
      scheduledTaskCompletionCreateSchema.parse({ date: "2026-11-27" }).date,
    ).toBe("2026-11-27");
  });
});
