import type { Project, RoutinePeriod } from "@relentless-groove/shared";
import { useId } from "react";
import { Button } from "../components/Button";
import { Input } from "../components/Input";
import { Select } from "../components/Select";
import { TagInput } from "../tasks/TagInput";

const PERIODS: RoutinePeriod[] = ["day", "week", "month", "year"];

export interface ClarifyActionsProps {
  busy: boolean;
  delegates: string[];
  contextTags: string[];
  projects: Project[];
  delegateName: string;
  setDelegateName: (value: string) => void;
  calendarDate: string;
  setCalendarDate: (value: string) => void;
  calendarTime: string;
  setCalendarTime: (value: string) => void;
  routineMinutes: string;
  setRoutineMinutes: (value: string) => void;
  routineEvery: string;
  setRoutineEvery: (value: string) => void;
  routinePeriod: RoutinePeriod;
  setRoutinePeriod: (value: RoutinePeriod) => void;
  scheduleEvery: string;
  setScheduleEvery: (value: string) => void;
  schedulePeriod: RoutinePeriod;
  setSchedulePeriod: (value: RoutinePeriod) => void;
  deferTags: string;
  setDeferTags: (value: string) => void;
  multiAction: boolean;
  setMultiAction: (value: boolean) => void;
  projectName: string;
  setProjectName: (value: string) => void;
  onDone: () => void;
  onIncubate: () => void;
  onDelete: () => void;
  onDelegate: () => void;
  onCalendar: () => void;
  onRoutine: () => void;
  onSchedule: () => void;
  onDefer: () => void;
}

function NotActionable({
  busy,
  onDelete,
  onIncubate,
}: Pick<ClarifyActionsProps, "busy" | "onDelete" | "onIncubate">) {
  return (
    <section className="flex flex-col gap-2">
      <h3 className="text-base font-semibold">Not actionable</h3>
      <div className="flex flex-wrap gap-2">
        <Button
          type="button"
          variant="danger"
          size="sm"
          disabled={busy}
          onClick={onDelete}
        >
          Delete
        </Button>
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy}
          onClick={onIncubate}
        >
          Incubate
        </Button>
      </div>
    </section>
  );
}

function ScheduleOutcome({
  busy,
  scheduleEvery,
  setScheduleEvery,
  schedulePeriod,
  setSchedulePeriod,
  onSchedule,
}: Pick<
  ClarifyActionsProps,
  | "busy"
  | "scheduleEvery"
  | "setScheduleEvery"
  | "schedulePeriod"
  | "setSchedulePeriod"
  | "onSchedule"
>) {
  return (
    <div className="flex flex-wrap items-end gap-2">
      <span className="pb-2 text-sm text-muted-foreground">Once</span>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Every
        <Input
          type="number"
          min="1"
          step="1"
          value={scheduleEvery}
          disabled={busy}
          onChange={(event) => setScheduleEvery(event.target.value)}
          size="sm"
        />
      </label>
      <label className="flex flex-col gap-1 text-sm text-muted-foreground">
        Period
        <Select
          value={schedulePeriod}
          disabled={busy}
          onChange={(event) =>
            setSchedulePeriod(event.target.value as RoutinePeriod)
          }
        >
          {PERIODS.map((period) => (
            <option key={period} value={period}>
              {period}
            </option>
          ))}
        </Select>
      </label>
      <Button
        type="button"
        variant="secondary"
        size="sm"
        disabled={busy}
        onClick={onSchedule}
      >
        Schedule
      </Button>
    </div>
  );
}

function TaskOutcomes({
  busy,
  delegates,
  delegateName,
  setDelegateName,
  calendarDate,
  setCalendarDate,
  calendarTime,
  setCalendarTime,
  routineMinutes,
  setRoutineMinutes,
  routineEvery,
  setRoutineEvery,
  routinePeriod,
  setRoutinePeriod,
  scheduleEvery,
  setScheduleEvery,
  schedulePeriod,
  setSchedulePeriod,
  onDone,
  onDelegate,
  onCalendar,
  onRoutine,
  onSchedule,
}: Pick<
  ClarifyActionsProps,
  | "busy"
  | "delegates"
  | "delegateName"
  | "setDelegateName"
  | "calendarDate"
  | "setCalendarDate"
  | "calendarTime"
  | "setCalendarTime"
  | "routineMinutes"
  | "setRoutineMinutes"
  | "routineEvery"
  | "setRoutineEvery"
  | "routinePeriod"
  | "setRoutinePeriod"
  | "scheduleEvery"
  | "setScheduleEvery"
  | "schedulePeriod"
  | "setSchedulePeriod"
  | "onDone"
  | "onDelegate"
  | "onCalendar"
  | "onRoutine"
  | "onSchedule"
>) {
  const delegateListId = useId();

  return (
    <>
      <div className="flex flex-wrap items-center gap-2">
        <Button
          type="button"
          variant="primary"
          size="sm"
          disabled={busy}
          onClick={onDone}
        >
          Done it now
        </Button>
      </div>

      <div className="flex flex-wrap items-end gap-2">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Delegate to
          <Input
            list={delegateListId}
            value={delegateName}
            disabled={busy}
            onChange={(event) => setDelegateName(event.target.value)}
            placeholder="Name"
            size="sm"
          />
          <datalist id={delegateListId}>
            {delegates.map((name) => (
              <option key={name} value={name} />
            ))}
          </datalist>
        </label>
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy || delegateName.trim() === ""}
          onClick={onDelegate}
        >
          Delegate
        </Button>
      </div>

      <div className="flex flex-wrap items-end gap-2">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Calendar date
          <Input
            type="date"
            value={calendarDate}
            disabled={busy}
            onChange={(event) => setCalendarDate(event.target.value)}
            size="sm"
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Time
          <Input
            type="time"
            value={calendarTime}
            disabled={busy}
            onChange={(event) => setCalendarTime(event.target.value)}
            size="sm"
          />
        </label>
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy || calendarDate === "" || calendarTime === ""}
          onClick={onCalendar}
        >
          Calendar
        </Button>
      </div>

      <div className="flex flex-wrap items-end gap-2">
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Minutes
          <Input
            type="number"
            min="0"
            step="any"
            value={routineMinutes}
            disabled={busy}
            onChange={(event) => setRoutineMinutes(event.target.value)}
            size="sm"
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Every
          <Input
            type="number"
            min="1"
            step="1"
            value={routineEvery}
            disabled={busy}
            onChange={(event) => setRoutineEvery(event.target.value)}
            size="sm"
          />
        </label>
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Period
          <Select
            value={routinePeriod}
            disabled={busy}
            onChange={(event) =>
              setRoutinePeriod(event.target.value as RoutinePeriod)
            }
          >
            {PERIODS.map((period) => (
              <option key={period} value={period}>
                {period}
              </option>
            ))}
          </Select>
        </label>
        <Button
          type="button"
          variant="secondary"
          size="sm"
          disabled={busy}
          onClick={onRoutine}
        >
          Routine
        </Button>
      </div>

      <ScheduleOutcome
        busy={busy}
        scheduleEvery={scheduleEvery}
        setScheduleEvery={setScheduleEvery}
        schedulePeriod={schedulePeriod}
        setSchedulePeriod={setSchedulePeriod}
        onSchedule={onSchedule}
      />
    </>
  );
}

function DeferOutcome({
  busy,
  contextTags,
  projects,
  deferTags,
  setDeferTags,
  multiAction,
  setMultiAction,
  projectName,
  setProjectName,
  onDefer,
}: Pick<
  ClarifyActionsProps,
  | "busy"
  | "contextTags"
  | "projects"
  | "deferTags"
  | "setDeferTags"
  | "multiAction"
  | "setMultiAction"
  | "projectName"
  | "setProjectName"
  | "onDefer"
>) {
  const projectListId = useId();

  return (
    <div className="flex flex-col gap-2">
      <div className="flex flex-col gap-1 text-sm text-muted-foreground">
        <span>Context tags</span>
        <TagInput
          value={deferTags}
          onChange={setDeferTags}
          suggestions={contextTags}
          ariaLabel="Context tags for the deferred task"
        />
      </div>
      <label className="flex items-center gap-2 text-sm text-muted-foreground">
        <input
          type="checkbox"
          checked={multiAction}
          disabled={busy}
          onChange={(event) => setMultiAction(event.target.checked)}
        />
        This takes more than one action
      </label>
      {multiAction && (
        <label className="flex flex-col gap-1 text-sm text-muted-foreground">
          Project
          <Input
            list={projectListId}
            value={projectName}
            disabled={busy}
            onChange={(event) => setProjectName(event.target.value)}
            size="sm"
          />
          <datalist id={projectListId}>
            {projects.map((project) => (
              <option key={project.id} value={project.name} />
            ))}
          </datalist>
        </label>
      )}
      <Button
        type="button"
        variant="secondary"
        size="sm"
        className="self-start"
        disabled={busy}
        onClick={onDefer}
      >
        Defer
      </Button>
    </div>
  );
}

/** The "not actionable" and "actionable" choices for the oldest inbox item. */
export function ClarifyActions(props: ClarifyActionsProps) {
  return (
    <div className="flex flex-col gap-4">
      <NotActionable {...props} />
      <section className="flex flex-col gap-3">
        <h3 className="text-base font-semibold">Actionable</h3>
        <TaskOutcomes {...props} />
        <DeferOutcome {...props} />
      </section>
    </div>
  );
}
