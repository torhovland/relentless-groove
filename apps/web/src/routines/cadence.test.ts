import { describe, expect, it } from "bun:test";
import type { Routine } from "@relentless-groove/shared";
import { cadenceLabel, sortByUnfulfilled, unfulfilledLabel } from "./cadence";

function routine(overrides: Partial<Routine> = {}): Routine {
  return {
    id: 1,
    title: "Study Spanish",
    notes: null,
    cadenceAmount: 30,
    cadenceUnit: "minutes",
    cadenceEvery: 1,
    cadencePeriod: "week",
    cadenceStart: "2026-11-23",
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

describe("cadenceLabel", () => {
  it("reads a single-period and a multi-period cadence", () => {
    expect(cadenceLabel(routine())).toBe("30 minutes every week");
    expect(
      cadenceLabel(routine({ cadenceEvery: 2, cadencePeriod: "year" })),
    ).toBe("30 minutes every 2 years");
  });
});

describe("sortByUnfulfilled", () => {
  it("puts the largest remaining amount first", () => {
    const result = sortByUnfulfilled([
      routine({
        id: 1,
        progress: { ...routine().progress, remaining: 10 },
      }),
      routine({
        id: 2,
        progress: { ...routine().progress, remaining: 40 },
      }),
    ]);
    expect(result.map((entry) => entry.id)).toEqual([2, 1]);
  });
});

describe("unfulfilledLabel", () => {
  it("describes the missing amount or the completed window", () => {
    expect(unfulfilledLabel(routine())).toBe("20 minutes unfulfilled");
    expect(
      unfulfilledLabel(
        routine({
          progress: { ...routine().progress, remaining: 0, complete: true },
        }),
      ),
    ).toBe("Done this week");
  });
});
