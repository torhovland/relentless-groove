import { describe, expect, it } from "bun:test";
import type { RoutineRow } from "../db/schema.js";
import { toRoutine } from "./serialize.js";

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
    cadenceStart: "2026-11-23",
    active: true,
    createdAt: new Date("2026-11-01T00:00:00Z"),
    updatedAt: new Date("2026-11-01T00:00:00Z"),
    ...overrides,
  };
}

describe("toRoutine", () => {
  it("sums only the logs inside the current week", () => {
    const parsed = toRoutine(
      routine(),
      [
        { date: "2026-11-22", amount: 90 },
        { date: "2026-11-23", amount: 10 },
        { date: "2026-11-27", amount: 5 },
      ],
      "2026-11-27",
    );

    expect(parsed.progress).toEqual({
      periodStart: "2026-11-23",
      periodEnd: "2026-11-29",
      amount: 15,
      target: 30,
      remaining: 15,
      complete: false,
      due: true,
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

  it("uses the calendar month for a monthly routine", () => {
    const parsed = toRoutine(
      routine({ cadenceAmount: 4, cadencePeriod: "month" }),
      [
        { date: "2026-10-31", amount: 1 },
        { date: "2026-11-01", amount: 2 },
      ],
      "2026-11-27",
    );

    expect(parsed.progress.periodStart).toBe("2026-11-01");
    expect(parsed.progress.periodEnd).toBe("2026-11-30");
    expect(parsed.progress.amount).toBe(2);
  });

  it("uses a multi-period window and reports the remaining amount", () => {
    const parsed = toRoutine(
      routine({
        cadenceAmount: 60,
        cadenceEvery: 2,
        cadencePeriod: "week",
        cadenceStart: "2026-11-23",
      }),
      [
        { date: "2026-11-16", amount: 10 },
        { date: "2026-11-23", amount: 20 },
      ],
      "2026-12-01",
    );

    expect(parsed.progress.periodStart).toBe("2026-11-23");
    expect(parsed.progress.periodEnd).toBe("2026-12-06");
    expect(parsed.progress.amount).toBe(20);
    expect(parsed.progress.remaining).toBe(40);
  });

  it("covers the calendar year for a yearly routine", () => {
    const parsed = toRoutine(
      routine({
        cadenceAmount: 12,
        cadencePeriod: "year",
        cadenceStart: "2026-01-01",
      }),
      [{ date: "2026-01-01", amount: 5 }],
      "2026-11-27",
    );

    expect(parsed.progress.periodStart).toBe("2026-01-01");
    expect(parsed.progress.periodEnd).toBe("2026-12-31");
  });
});
