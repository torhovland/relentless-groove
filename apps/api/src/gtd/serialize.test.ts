import { describe, expect, it } from "bun:test";
import type { RoutineRow, ScheduledTaskRow } from "../db/schema.js";
import { toRoutine, toScheduledTask } from "./serialize.js";

function routine(overrides: Partial<RoutineRow> = {}): RoutineRow {
  return {
    id: 1,
    userId: 1,
    areaId: null,
    projectId: null,
    title: "Study Spanish",
    notes: null,
    cadenceAmount: 30,
    cadenceUnit: "minutes",
    cadenceEvery: 1,
    cadencePeriod: "week",
    active: true,
    timerStartedAt: null,
    createdAt: new Date("2026-11-01T00:00:00Z"),
    updatedAt: new Date("2026-11-01T00:00:00Z"),
    ...overrides,
  };
}

describe("toRoutine", () => {
  it("carries the server timer start as an ISO timestamp or null", () => {
    expect(toRoutine(routine(), [], "2026-11-27").timerStartedAt).toBeNull();
    expect(
      toRoutine(
        routine({ timerStartedAt: new Date("2026-11-27T09:00:00.000Z") }),
        [],
        "2026-11-27",
      ).timerStartedAt,
    ).toBe("2026-11-27T09:00:00.000Z");
  });

  it("sums only the logs inside the rolling week", () => {
    const parsed = toRoutine(
      routine(),
      [
        { date: "2026-11-20", amount: 90 },
        { date: "2026-11-21", amount: 10 },
        { date: "2026-11-27", amount: 5 },
      ],
      "2026-11-27",
    );

    expect(parsed.progress).toEqual({
      periodStart: "2026-11-21",
      periodEnd: "2026-11-27",
      amount: 15,
      target: 30,
      remaining: 15,
      complete: false,
      due: true,
      lastActivityDate: "2026-11-27",
      overduePercent: 100,
    });
  });

  it("completes when the target is reached and rounds floating point sums", () => {
    const parsed = toRoutine(
      routine({ cadenceAmount: 0.3, cadencePeriod: "day" }),
      [
        { date: "2026-11-27", amount: 0.1 },
        { date: "2026-11-27", amount: 0.2 },
      ],
      "2026-11-27",
    );

    expect(parsed.progress.amount).toBe(0.3);
    expect(parsed.progress.complete).toBe(true);
    expect(parsed.progress.due).toBe(false);
  });

  it("uses a rolling month for a monthly routine", () => {
    const parsed = toRoutine(
      routine({ cadenceAmount: 4, cadencePeriod: "month" }),
      [
        { date: "2026-10-27", amount: 1 },
        { date: "2026-11-01", amount: 2 },
      ],
      "2026-11-27",
    );

    expect(parsed.progress.periodStart).toBe("2026-10-28");
    expect(parsed.progress.periodEnd).toBe("2026-11-27");
    expect(parsed.progress.amount).toBe(2);
  });

  it("uses a multi-period window and reports the remaining amount", () => {
    const parsed = toRoutine(
      routine({
        cadenceAmount: 60,
        cadenceEvery: 2,
        cadencePeriod: "week",
      }),
      [
        { date: "2026-11-16", amount: 10 },
        { date: "2026-11-23", amount: 20 },
      ],
      "2026-12-01",
    );

    expect(parsed.progress.periodStart).toBe("2026-11-18");
    expect(parsed.progress.periodEnd).toBe("2026-12-01");
    expect(parsed.progress.amount).toBe(20);
    expect(parsed.progress.remaining).toBe(40);
  });

  it("covers a rolling year for a yearly routine", () => {
    const parsed = toRoutine(
      routine({
        cadenceAmount: 12,
        cadencePeriod: "year",
      }),
      [{ date: "2026-01-01", amount: 5 }],
      "2026-11-27",
    );

    expect(parsed.progress.periodStart).toBe("2025-11-28");
    expect(parsed.progress.periodEnd).toBe("2026-11-27");
  });

  it("measures how overdue a routine with no activity this period is", () => {
    const parsed = toRoutine(
      routine({ cadencePeriod: "week" }),
      [{ date: "2026-11-06", amount: 10 }],
      "2026-11-27",
    );

    expect(parsed.progress.amount).toBe(0);
    expect(parsed.progress.lastActivityDate).toBe("2026-11-06");
    expect(parsed.progress.overduePercent).toBe(300);
  });
});

function scheduledTask(
  overrides: Partial<ScheduledTaskRow> = {},
): ScheduledTaskRow {
  return {
    id: 1,
    userId: 1,
    title: "Review",
    notes: null,
    cadenceEvery: 1,
    cadencePeriod: "week",
    builtIn: true,
    createdAt: new Date("2026-10-01T00:00:00Z"),
    updatedAt: new Date("2026-10-01T00:00:00Z"),
    ...overrides,
  };
}

describe("toScheduledTask", () => {
  it("is completed by a completion inside the rolling week", () => {
    const parsed = toScheduledTask(
      scheduledTask(),
      [{ date: "2026-11-20" }, { date: "2026-11-27" }],
      "2026-11-27",
    );

    expect(parsed.progress).toEqual({
      periodStart: "2026-11-21",
      periodEnd: "2026-11-27",
      completed: true,
      due: false,
      lastCompletedDate: "2026-11-27",
      overduePercent: 100,
    });
  });

  it("is overdue when the last completion is three weekly periods ago", () => {
    const parsed = toScheduledTask(
      scheduledTask(),
      [{ date: "2026-11-06" }],
      "2026-11-27",
    );

    expect(parsed.progress.completed).toBe(false);
    expect(parsed.progress.due).toBe(true);
    expect(parsed.progress.lastCompletedDate).toBe("2026-11-06");
    expect(parsed.progress.overduePercent).toBe(300);
  });

  it("counts from its creation when it has never been completed", () => {
    const parsed = toScheduledTask(
      scheduledTask({ createdAt: new Date("2026-11-06T00:00:00Z") }),
      [],
      "2026-11-27",
    );

    expect(parsed.progress.completed).toBe(false);
    expect(parsed.progress.lastCompletedDate).toBeNull();
    expect(parsed.progress.overduePercent).toBe(300);
  });
});
