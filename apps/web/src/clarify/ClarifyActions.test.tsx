import { describe, expect, it } from "bun:test";
import { render, screen } from "@testing-library/react";
import { ClarifyActions, type ClarifyActionsProps } from "./ClarifyActions";

const props: ClarifyActionsProps = {
  busy: false,
  delegates: [],
  contextTags: [],
  delegateName: "",
  setDelegateName: () => undefined,
  calendarDate: "2026-11-29",
  setCalendarDate: () => undefined,
  calendarTime: "08:00",
  setCalendarTime: () => undefined,
  routineMinutes: "30",
  setRoutineMinutes: () => undefined,
  routineEvery: "1",
  setRoutineEvery: () => undefined,
  routinePeriod: "week",
  setRoutinePeriod: () => undefined,
  scheduleEvery: "1",
  setScheduleEvery: () => undefined,
  schedulePeriod: "week",
  setSchedulePeriod: () => undefined,
  deferTags: "",
  setDeferTags: () => undefined,
  multiAction: false,
  setMultiAction: () => undefined,
  onDone: () => undefined,
  onIncubate: () => undefined,
  onDelete: () => undefined,
  onDelegate: () => undefined,
  onCalendar: () => undefined,
  onRoutine: () => undefined,
  onSchedule: () => undefined,
  onDefer: () => undefined,
};

describe("ClarifyActions", () => {
  it("renders the routine and schedule rows as one unlabelled line each", () => {
    render(<ClarifyActions {...props} />);

    expect(screen.getByText("minutes every")).toBeDefined();
    expect(screen.getByText("Once every")).toBeDefined();
    expect(screen.getByLabelText("Routine amount in minutes")).toBeDefined();
    expect(screen.getByLabelText("Routine interval")).toBeDefined();
    expect(screen.getByLabelText("Routine period")).toBeDefined();
    expect(screen.getByLabelText("Scheduled task interval")).toBeDefined();
    expect(screen.getByLabelText("Scheduled task period")).toBeDefined();
    expect(screen.getByRole("button", { name: "Routine" })).toBeDefined();
    expect(screen.getByRole("button", { name: "Schedule" })).toBeDefined();
    expect(screen.queryByText("Minutes")).toBeNull();
    expect(screen.queryByText("Every")).toBeNull();
    expect(screen.queryByText("Period")).toBeNull();
  });

  it("does not ask for a project name when the outcome takes more than one action", () => {
    render(<ClarifyActions {...props} multiAction />);

    expect(screen.queryByLabelText("Project")).toBeNull();
  });
});
