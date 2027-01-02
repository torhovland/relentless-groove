import { describe, expect, it } from "bun:test";
import { timerElapsedMinutes } from "./timer.js";

describe("timerElapsedMinutes", () => {
  it("rounds elapsed time to hundredths of a minute", () => {
    const startedAt = new Date("2026-11-27T09:00:00.000Z");
    expect(
      timerElapsedMinutes(startedAt, new Date("2026-11-27T09:12:20.000Z")),
    ).toBe(12.33);
  });

  it("never reports negative minutes for a future start", () => {
    const startedAt = new Date("2026-11-27T09:05:00.000Z");
    expect(
      timerElapsedMinutes(startedAt, new Date("2026-11-27T09:00:00.000Z")),
    ).toBe(0);
  });
});
