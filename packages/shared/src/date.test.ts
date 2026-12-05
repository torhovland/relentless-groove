import { describe, expect, it } from "bun:test";
import {
  cadenceRange,
  dateSchema,
  daysBetween,
  overduePercent,
  type Period,
} from "./date.js";

/** A single-period rolling window, which is cadenceRange with every = 1. */
function periodRange(date: string, period: Period) {
  return cadenceRange(date, period, 1);
}

describe("dateSchema", () => {
  it("accepts a calendar date and rejects other shapes", () => {
    expect(dateSchema.parse("2026-11-27")).toBe("2026-11-27");
    expect(() => dateSchema.parse("27/11/2026")).toThrow();
  });
});

describe("cadenceRange", () => {
  it("rolls the day, week and month back from the date being measured", () => {
    expect(periodRange("2026-11-27", "day")).toEqual({
      start: "2026-11-27",
      end: "2026-11-27",
    });
    expect(periodRange("2026-11-27", "week")).toEqual({
      start: "2026-11-21",
      end: "2026-11-27",
    });
    expect(periodRange("2026-11-27", "month")).toEqual({
      start: "2026-10-28",
      end: "2026-11-27",
    });
  });

  it("handles a leap February and a window across a month boundary", () => {
    expect(periodRange("2028-02-10", "month")).toEqual({
      start: "2028-01-11",
      end: "2028-02-10",
    });
    expect(periodRange("2026-11-01", "week")).toEqual({
      start: "2026-10-26",
      end: "2026-11-01",
    });
  });

  it("rolls a full year back from the date being measured", () => {
    expect(periodRange("2026-11-27", "year")).toEqual({
      start: "2025-11-28",
      end: "2026-11-27",
    });
  });

  it("spans two rolling weeks from the date being measured", () => {
    expect(cadenceRange("2026-11-27", "week", 2)).toEqual({
      start: "2026-11-14",
      end: "2026-11-27",
    });
    expect(cadenceRange("2026-12-07", "week", 2)).toEqual({
      start: "2026-11-24",
      end: "2026-12-07",
    });
  });

  it("spans three rolling months and two rolling years", () => {
    expect(cadenceRange("2027-02-15", "month", 3)).toEqual({
      start: "2026-11-16",
      end: "2027-02-15",
    });
    expect(cadenceRange("2029-06-01", "year", 2)).toEqual({
      start: "2027-06-02",
      end: "2029-06-01",
    });
  });
});

describe("daysBetween", () => {
  it("counts whole calendar days in UTC", () => {
    expect(daysBetween("2026-11-06", "2026-11-27")).toBe(21);
    expect(daysBetween("2026-11-27", "2026-11-27")).toBe(0);
  });
});

describe("overduePercent", () => {
  it("grows by 100 for every full weekly period without activity", () => {
    expect(overduePercent("2026-11-06", "2026-11-27", "week", 1)).toBe(300);
    expect(overduePercent("2026-11-20", "2026-11-27", "week", 1)).toBe(100);
  });

  it("treats a commitment with no activity ever as one period overdue", () => {
    expect(overduePercent(null, "2026-11-27", "week", 1)).toBe(100);
    expect(overduePercent(null, "2026-11-27", "month", 1)).toBe(100);
  });

  it("counts from the start date when the commitment has no activity", () => {
    expect(overduePercent(null, "2026-11-27", "week", 1, "2026-11-06")).toBe(
      300,
    );
    expect(overduePercent(null, "2026-11-27", "week", 1, "2026-11-27")).toBe(
      100,
    );
  });

  it("uses the full multi-period window as the denominator", () => {
    expect(overduePercent("2026-11-06", "2026-11-27", "week", 2)).toBe(150);
  });
});
