import { describe, expect, it } from "bun:test";
import { dateSchema, periodRange } from "./date.js";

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
});
