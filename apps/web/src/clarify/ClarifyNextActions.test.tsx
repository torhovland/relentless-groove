import { describe, expect, it } from "bun:test";
import type { Routine, Task } from "@relentless-groove/shared";
import { render, screen, within } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { ClarifyNextActions } from "./ClarifyNextActions";

const NOW = { date: "2026-11-29", time: "12:00" };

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

describe("ClarifyNextActions", () => {
  it("shows the expired calendar item, routines and a done-it-now action", async () => {
    const user = userEvent.setup();
    let completed = 0;
    render(
      <ClarifyNextActions
        tasks={[
          task({
            id: 1,
            title: "Old meeting",
            scheduledDate: "2026-11-27",
            scheduledTime: "09:00",
          }),
          task({ id: 2, title: "Fresh action" }),
        ]}
        routines={[
          routine({
            id: 1,
            title: "Small gap",
            progress: { ...routine().progress, remaining: 10 },
          }),
          routine({
            id: 2,
            title: "Big gap",
            progress: { ...routine().progress, remaining: 40 },
          }),
        ]}
        now={NOW}
        busy={false}
        onComplete={() => (completed += 1)}
        onLog={() => Promise.resolve()}
      />,
    );

    expect(screen.getByText("expired 2 days ago")).toBeDefined();
    const expiredSection = screen.getByText("Expired from the calendar")
      .parentElement as HTMLElement;
    expect(within(expiredSection).getByText("Old meeting")).toBeDefined();
    expect(screen.getByText(/40 minutes unfulfilled/)).toBeDefined();
    expect(screen.getByText(/10 minutes unfulfilled/)).toBeDefined();

    await user.click(
      within(expiredSection).getByRole("button", { name: "Done it now" }),
    );
    expect(completed).toBe(1);
  });
});
