import { afterEach, describe, expect, it, setSystemTime } from "bun:test";
import type { Routine } from "@relentless-groove/shared";
import { render, screen, waitFor } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { RoutineEffortForm } from "./RoutineEffortForm";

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

describe("RoutineEffortForm", () => {
  afterEach(() => {
    setSystemTime();
  });

  it("names the unit in the field label and logs the typed amount", async () => {
    const user = userEvent.setup();
    let logged = 0;
    render(
      <RoutineEffortForm
        routine={routine()}
        busy={false}
        onLog={(_routine, amount) => {
          logged = amount;
          return Promise.resolve();
        }}
      />,
    );

    const field = screen.getByLabelText("Amount in minutes");
    await user.type(field, "20");
    await user.click(screen.getByRole("button", { name: "Log effort" }));

    await waitFor(() => expect(logged).toBe(20));
  });

  it("logs the remaining amount from Done it now", async () => {
    const user = userEvent.setup();
    let logged = 0;
    render(
      <RoutineEffortForm
        routine={routine()}
        busy={false}
        onLog={(_routine, amount) => {
          logged = amount;
          return Promise.resolve();
        }}
      />,
    );

    await user.click(screen.getByRole("button", { name: "Done it now" }));

    await waitFor(() => expect(logged).toBe(20));
  });

  it("hides Done it now when the cadence is already fulfilled", () => {
    render(
      <RoutineEffortForm
        routine={routine({
          progress: {
            ...routine().progress,
            remaining: 0,
            complete: true,
            due: false,
          },
        })}
        busy={false}
        onLog={() => Promise.resolve()}
      />,
    );

    expect(screen.queryByRole("button", { name: "Done it now" })).toBeNull();
  });

  it("shows a server-started timer and stops it through the server", async () => {
    setSystemTime(new Date("2026-11-27T09:01:00.000Z"));
    const user = userEvent.setup();
    let stopped = 0;
    render(
      <RoutineEffortForm
        routine={routine({ timerStartedAt: "2026-11-27T09:00:00.000Z" })}
        busy={false}
        onLog={() => Promise.resolve()}
        onStartTimer={() => Promise.resolve()}
        onStopTimer={() => {
          stopped += 1;
          return Promise.resolve();
        }}
      />,
    );

    expect(screen.getByRole("button", { name: "Stop timer" })).toBeDefined();
    expect(screen.getByText("01:00")).toBeDefined();

    await user.click(screen.getByRole("button", { name: "Stop timer" }));
    await waitFor(() => expect(stopped).toBe(1));
  });

  it("starts the shared timer through the server callback", async () => {
    const user = userEvent.setup();
    let started = 0;
    render(
      <RoutineEffortForm
        routine={routine()}
        busy={false}
        onLog={() => Promise.resolve()}
        onStartTimer={() => {
          started += 1;
          return Promise.resolve();
        }}
        onStopTimer={() => Promise.resolve()}
      />,
    );

    await user.click(screen.getByRole("button", { name: "Start timer" }));
    await waitFor(() => expect(started).toBe(1));
  });

  it("keeps the action label on one line", () => {
    render(
      <RoutineEffortForm
        routine={routine()}
        busy={false}
        onLog={() => Promise.resolve()}
      />,
    );

    expect(
      screen.getByRole("button", { name: "Log effort" }).className,
    ).toContain("whitespace-nowrap");
  });
});
