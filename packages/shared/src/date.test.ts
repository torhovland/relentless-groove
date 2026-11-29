import { describe, expect, it } from "bun:test";
import { cadenceRange, dateSchema, type Period } from "./date.js";

/** A single-period window, which is what cadenceRange means with every = 1. */
function periodRange(date: string, period: Period) {
  return cadenceRange(date, period, 1, date);
}

describe("dateSchema", () => {
  it("accepts a calendar date and rejects other shapes", () => {
    expect(dateSchema.parse("2026-11-27")).toBe("2026-11-27");
    expect(() => dateSchema.parse("27/11/2026")).toThrow();
  });
});

describe("periodRange", () => {
  it("covers the day, the Monday–Sunday week and the calendar month", () => {
    expect(periodRange("2026-11-27", "day")).toEqual({
      start: "2026-11-27",
      end: "2026-11-27",
    });
    expect(periodRange("2026-11-27", "week")).toEqual({
      start: "2026-11-23",
      end: "2026-11-29",
    });
    expect(periodRange("2026-11-27", "month")).toEqual({
      start: "2026-11-01",
      end: "2026-11-30",
    });
  });

  it("handles a leap February and a week across a month boundary", () => {
    expect(periodRange("2028-02-10", "month")).toEqual({
      start: "2028-02-01",
      end: "2028-02-29",
    });
    expect(periodRange("2026-11-01", "week")).toEqual({
      start: "2026-10-26",
      end: "2026-11-01",
    });
  });

  it("covers the calendar year", () => {
    expect(periodRange("2026-11-27", "year")).toEqual({
      start: "2026-01-01",
      end: "2026-12-31",
    });
  });
});

describe("cadenceRange", () => {
  it("spans two weeks from the week that contains the cadence start", () => {
    expect(cadenceRange("2026-11-27", "week", 2, "2026-11-23")).toEqual({
      start: "2026-11-23",
      end: "2026-12-06",
    });
    expect(cadenceRange("2026-12-07", "week", 2, "2026-11-23")).toEqual({
      start: "2026-12-07",
      end: "2026-12-20",
    });
  });

  it("spans whole months and years from the cadence start", () => {
    expect(cadenceRange("2027-02-15", "month", 3, "2026-11-01")).toEqual({
      start: "2027-02-01",
      end: "2027-04-30",
    });
    expect(cadenceRange("2029-06-01", "year", 2, "2026-01-01")).toEqual({
      start: "2028-01-01",
      end: "2029-12-31",
    });
  });
});
