import { describe, expect, it } from "bun:test";
import type { Task } from "@relentless-groove/shared";
import {
  expiredCalendarTasks,
  expiredLabel,
  oldestInbox,
  shuffled,
} from "./clarify";

function task(overrides: Partial<Task> = {}): Task {
  return {
    id: 1,
    title: "Buy milk",
    notes: null,
    status: "next",
    context: null,
    contexts: [],
    delegatedTo: null,
    projectId: null,
    areaId: null,
    dueDate: null,
    scheduledDate: null,
    scheduledTime: null,
    completedAt: null,
    createdAt: "2026-11-27T09:00:00.000Z",
    updatedAt: "2026-11-27T09:00:00.000Z",
    ...overrides,
  };
}

describe("oldestInbox", () => {
  it("returns the earliest captured item", () => {
    const oldest = oldestInbox([
      task({ id: 2, createdAt: "2026-11-27T10:00:00.000Z" }),
      task({ id: 1, createdAt: "2026-11-26T10:00:00.000Z" }),
    ]);
    expect(oldest?.id).toBe(1);
  });

  it("returns null for an empty inbox", () => {
    expect(oldestInbox([])).toBeNull();
  });
});

describe("expiredCalendarTasks", () => {
  it("puts the longest expired calendar item first", () => {
    const now = { date: "2026-11-29", time: "12:00" };
    const result = expiredCalendarTasks(
      [
        task({
          id: 1,
          scheduledDate: "2026-11-28",
          scheduledTime: "09:00",
        }),
        task({
          id: 2,
          scheduledDate: "2026-11-27",
          scheduledTime: "09:00",
        }),
        task({
          id: 3,
          scheduledDate: "2026-11-29",
          scheduledTime: "13:00",
        }),
        task({
          id: 4,
          scheduledDate: "2026-11-27",
        }),
      ],
      now,
    );
    expect(result.map((entry) => entry.id)).toEqual([2, 1]);
  });

  it("describes how long ago the item expired", () => {
    const now = { date: "2026-11-29", time: "12:00" };
    expect(
      expiredLabel(
        task({ scheduledDate: "2026-11-29", scheduledTime: "10:30" }),
        now,
      ),
    ).toBe("expired 1 hour ago");
    expect(
      expiredLabel(
        task({ scheduledDate: "2026-11-27", scheduledTime: "12:00" }),
        now,
      ),
    ).toBe("expired 2 days ago");
    expect(
      expiredLabel(
        task({ scheduledDate: "2026-11-29", scheduledTime: "11:45" }),
        now,
      ),
    ).toBe("expired 15 minutes ago");
  });
});

describe("shuffled", () => {
  it("keeps every item and leaves the input alone", () => {
    const input = [1, 2, 3, 4];
    const result = shuffled(input, () => 0);
    expect(result).toHaveLength(input.length);
    expect([...result].sort()).toEqual([1, 2, 3, 4]);
    expect(input).toEqual([1, 2, 3, 4]);
  });
});
