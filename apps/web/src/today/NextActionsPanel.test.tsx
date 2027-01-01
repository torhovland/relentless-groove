import { describe, expect, it } from "bun:test";
import type { Routine, ScheduledTask, Task } from "@relentless-groove/shared";
import { render, screen, waitFor, within } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { NextActionsPanel } from "./NextActionsPanel";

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
    areaId: null,
    projectId: null,
    active: true,
    timerStartedAt: null,
    progress: {
      periodStart: "2026-11-23",
      periodEnd: "2026-11-29",
      amount: 10,
      target: 30,
      remaining: 20,
      complete: false,
      due: true,
      lastActivityDate: "2026-11-27",
      overduePercent: 100,
    },
    createdAt: "2026-11-23T09:00:00.000Z",
    updatedAt: "2026-11-23T09:00:00.000Z",
    ...overrides,
  };
}

function scheduledTask(overrides: Partial<ScheduledTask> = {}): ScheduledTask {
  return {
    id: 1,
    title: "Review",
    notes: null,
    cadenceEvery: 1,
    cadencePeriod: "week",
    builtIn: true,
    progress: {
      periodStart: "2026-11-23",
      periodEnd: "2026-11-29",
      completed: false,
      due: true,
      lastCompletedDate: "2026-11-06",
      overduePercent: 319,
    },
    createdAt: "2026-10-01T09:00:00.000Z",
    updatedAt: "2026-10-01T09:00:00.000Z",
    ...overrides,
  };
}

describe("NextActionsPanel", () => {
  it("shows the expired calendar item, routines and a done-it-now action", async () => {
    const user = userEvent.setup();
    let completed = 0;
    const logged: Array<{ id: number; amount: number }> = [];
    render(
      <NextActionsPanel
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
        scheduledTasks={[scheduledTask()]}
        now={NOW}
        busy={false}
        error={null}
        onComplete={() => (completed += 1)}
        onCompleteScheduled={() => (completed += 10)}
        onLog={(routine, amount) => {
          logged.push({ id: routine.id, amount });
          return Promise.resolve();
        }}
      />,
    );

    expect(
      screen.getAllByRole("heading", { name: "Next actions" }),
    ).toHaveLength(1);
    expect(screen.getByText("expired 2 days ago")).toBeDefined();
    const expiredSection = screen.getByText("Expired from the calendar")
      .parentElement as HTMLElement;
    expect(within(expiredSection).getByText("Old meeting")).toBeDefined();
    expect(screen.getByText(/40 minutes unfulfilled/)).toBeDefined();
    expect(screen.getByText(/10 minutes unfulfilled/)).toBeDefined();
    expect(screen.getByText(/319% overdue/)).toBeDefined();
    expect(screen.getByRole("button", { name: "Open review" })).toBeDefined();

    const recurringSection = screen.getByText("Routines and scheduled tasks")
      .parentElement as HTMLElement;
    const reviewRow = within(recurringSection)
      .getByText("Review")
      .closest("li") as HTMLElement;
    await user.click(
      within(reviewRow).getByRole("button", { name: "Done it now" }),
    );
    expect(completed).toBe(10);

    const routineRow = within(recurringSection)
      .getByText("Small gap")
      .closest("li") as HTMLElement;
    await user.click(
      within(routineRow).getByRole("button", { name: "Done it now" }),
    );
    await waitFor(() => expect(logged).toEqual([{ id: 1, amount: 10 }]));

    await user.click(
      within(expiredSection).getByRole("button", { name: "Done it now" }),
    );
    expect(completed).toBe(11);
  });

  it("renders nothing when there is no recurring work or next action", () => {
    const { container } = render(
      <NextActionsPanel
        tasks={[]}
        routines={[]}
        scheduledTasks={[]}
        now={NOW}
        busy={false}
        error={null}
        onComplete={() => undefined}
        onCompleteScheduled={() => undefined}
        onLog={() => Promise.resolve()}
      />,
    );

    expect(container.childElementCount).toBe(0);
    expect(screen.queryByRole("heading", { name: "Next actions" })).toBeNull();
  });
});
