import { describe, expect, it } from "bun:test";
import type { Routine } from "@relentless-groove/shared";
import {
  amountLabel,
  cadenceLabel,
  sortByUnfulfilled,
  unfulfilledLabel,
} from "./cadence";

function routine(overrides: Partial<Routine> = {}): Routine {
  return {
    id: 1,
    title: "Study Spanish",
    notes: null,
    cadenceAmount: 30,
    cadenceUnit: "minutes",
    cadenceEvery: 1,
    cadencePeriod: "week",
    areaId: null,
    projectId: null,
    active: true,
    progress: {
      periodStart: "2026-11-23",
      periodEnd: "2026-11-29",
      amount: 10,
      target: 30,
      remaining: 20,
      complete: false,
      due: true,
    },
    createdAt: "2026-11-23T09:00:00.000Z",
    updatedAt: "2026-11-23T09:00:00.000Z",
    ...overrides,
  };
}

describe("amountLabel", () => {
  it("keeps a whole minute count in minutes", () => {
    expect(amountLabel(30, "minutes")).toBe("30 minutes");
    expect(amountLabel(1, "minutes")).toBe("1 minute");
    expect(amountLabel(0, "minutes")).toBe("0 minutes");
  });

  it("turns a fractional minute into whole seconds", () => {
    expect(amountLabel(20.5, "minutes")).toBe("20 minutes 30 seconds");
    expect(amountLabel(1.012, "minutes")).toBe("1 minute 1 second");
    expect(amountLabel(0.3, "minutes")).toBe("18 seconds");
  });

  it("rounds to the nearest whole second", () => {
    expect(amountLabel(10.333, "minutes")).toBe("10 minutes 20 seconds");
    expect(amountLabel(0.999, "minutes")).toBe("1 minute");
  });

  it("leaves a non-minute unit alone", () => {
    expect(amountLabel(1.5, "hours")).toBe("1.5 hours");
    expect(amountLabel(2.5, "sessions")).toBe("2.5 sessions");
  });
});

describe("cadenceLabel", () => {
  it("reads a single-period and a multi-period cadence", () => {
    expect(cadenceLabel(routine())).toBe("30 minutes every week");
    expect(
      cadenceLabel(routine({ cadenceEvery: 2, cadencePeriod: "year" })),
    ).toBe("30 minutes every 2 years");
  });

  it("writes a fractional minute cadence in minutes and seconds", () => {
    expect(cadenceLabel(routine({ cadenceAmount: 0.5 }))).toBe(
      "30 seconds every week",
    );
  });
});

describe("sortByUnfulfilled", () => {
  it("puts the largest missing share first", () => {
    const result = sortByUnfulfilled([
      routine({
        id: 1,
        progress: { ...routine().progress, remaining: 10 },
      }),
      routine({
        id: 2,
        progress: { ...routine().progress, remaining: 20 },
      }),
    ]);
    expect(result.map((entry) => entry.id)).toEqual([2, 1]);
  });

  it("puts a longer cadence first when the missing share is equal", () => {
    const result = sortByUnfulfilled([
      routine({
        id: 1,
        cadencePeriod: "week",
        progress: {
          ...routine().progress,
          periodStart: "2026-11-23",
          periodEnd: "2026-11-29",
          remaining: 15,
        },
      }),
      routine({
        id: 2,
        cadencePeriod: "year",
        progress: {
          ...routine().progress,
          periodStart: "2025-11-30",
          periodEnd: "2026-11-29",
          remaining: 15,
        },
      }),
    ]);
    expect(result.map((entry) => entry.id)).toEqual([2, 1]);
  });

  it("still puts a fully missed weekly routine before a half-done yearly one", () => {
    const result = sortByUnfulfilled([
      routine({
        id: 1,
        cadencePeriod: "year",
        progress: {
          ...routine().progress,
          periodStart: "2025-11-30",
          periodEnd: "2026-11-29",
          remaining: 15,
        },
      }),
      routine({
        id: 2,
        cadencePeriod: "week",
        progress: {
          ...routine().progress,
          periodStart: "2026-11-23",
          periodEnd: "2026-11-29",
          remaining: 30,
        },
      }),
    ]);
    expect(result.map((entry) => entry.id)).toEqual([2, 1]);
  });
});

describe("unfulfilledLabel", () => {
  it("describes the missing amount and share, or the completed window", () => {
    expect(unfulfilledLabel(routine())).toBe("20 minutes unfulfilled (67%)");
    expect(
      unfulfilledLabel(
        routine({
          progress: { ...routine().progress, remaining: 0, complete: true },
        }),
      ),
    ).toBe("Done this week");
  });

  it("writes a fractional remaining amount in minutes and seconds", () => {
    expect(
      unfulfilledLabel(
        routine({
          progress: { ...routine().progress, remaining: 19.38 },
        }),
      ),
    ).toBe("19 minutes 23 seconds unfulfilled (65%)");
  });
});
