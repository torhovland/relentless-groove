import type {
  Area,
  AreaCreate,
  AreaUpdate,
  Project,
  ProjectCreate,
  ProjectStatus,
  ProjectUpdate,
  Routine,
  RoutineCreate,
  RoutineLog,
  RoutineLogCreate,
  RoutineUpdate,
  ScheduledTask,
  ScheduledTaskCompletion,
  ScheduledTaskCompletionCreate,
  ScheduledTaskCreate,
  ScheduledTaskUpdate,
  Task,
  TaskCreate,
  TaskStatus,
  TaskUpdate,
} from "@relentless-groove/shared";

/** The optional filters a task list accepts. */
export interface TaskFilter {
  status?: TaskStatus | undefined;
  projectId?: number | undefined;
  areaId?: number | undefined;
}

export interface AreaStore {
  list(userId: number): Promise<Area[]>;
  create(userId: number, input: AreaCreate): Promise<Area>;
  update(userId: number, id: number, input: AreaUpdate): Promise<Area | null>;
  remove(userId: number, id: number): Promise<boolean>;
}

export interface ProjectStore {
  list(userId: number, status?: ProjectStatus): Promise<Project[]>;
  create(userId: number, input: ProjectCreate): Promise<Project>;
  update(
    userId: number,
    id: number,
    input: ProjectUpdate,
  ): Promise<Project | null>;
  remove(userId: number, id: number): Promise<boolean>;
}

export interface TaskStore {
  list(userId: number, filter?: TaskFilter): Promise<Task[]>;
  create(userId: number, input: TaskCreate): Promise<Task>;
  update(userId: number, id: number, input: TaskUpdate): Promise<Task | null>;
  remove(userId: number, id: number): Promise<boolean>;
}

export interface RoutineStore {
  list(userId: number, today: string): Promise<Routine[]>;
  create(userId: number, input: RoutineCreate, today: string): Promise<Routine>;
  update(
    userId: number,
    id: number,
    input: RoutineUpdate,
    today: string,
  ): Promise<Routine | null>;
  remove(userId: number, id: number): Promise<boolean>;
  addLog(
    userId: number,
    routineId: number,
    input: RoutineLogCreate,
    today: string,
  ): Promise<RoutineLog | null>;
  listLogs(userId: number, routineId: number): Promise<RoutineLog[] | null>;
  startTimer(
    userId: number,
    routineId: number,
    today: string,
  ): Promise<Routine | null>;
  stopTimer(
    userId: number,
    routineId: number,
    today: string,
  ): Promise<Routine | null>;
}

/** The outcome of deleting a scheduled task, whose built-in row is protected. */
export type ScheduledTaskRemoveResult = "deleted" | "not_found" | "protected";

export interface ScheduledTaskStore {
  list(userId: number, today: string): Promise<ScheduledTask[]>;
  create(
    userId: number,
    input: ScheduledTaskCreate,
    today: string,
  ): Promise<ScheduledTask>;
  update(
    userId: number,
    id: number,
    input: ScheduledTaskUpdate,
    today: string,
  ): Promise<ScheduledTask | null>;
  remove(userId: number, id: number): Promise<ScheduledTaskRemoveResult>;
  addCompletion(
    userId: number,
    scheduledTaskId: number,
    input: ScheduledTaskCompletionCreate,
    today: string,
  ): Promise<ScheduledTaskCompletion | null>;
}
