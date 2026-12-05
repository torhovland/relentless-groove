import {
  dashboardSchema,
  type Dashboard,
  type Project,
  type Routine,
  type ScheduledTask,
  type Task,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { getUser } from "../auth/middleware.js";
import type {
  ProjectStore,
  RoutineStore,
  ScheduledTaskStore,
  TaskStore,
} from "../gtd/stores.js";
import { dateQuerySchema, requestedDate } from "../http/query.js";
import { zValidator } from "../http/validation.js";

/** The tasks that deserve attention on `date`, not in a later period. */
function todayTasks(tasks: Task[], date: string): Task[] {
  return tasks.filter(
    (task) =>
      task.status === "next" &&
      ((task.scheduledDate !== null && task.scheduledDate <= date) ||
        (task.dueDate !== null && task.dueDate <= date)),
  );
}

/**
 * Active projects that have no next action. This is the review's most useful
 * question: a project without a visible next step is stalled.
 */
function stalledProjects(projects: Project[], tasks: Task[]): Project[] {
  const withNextAction = new Set(
    tasks
      .filter((task) => task.status === "next" && task.projectId !== null)
      .map((task) => task.projectId),
  );
  return projects.filter((project) => !withNextAction.has(project.id));
}

/** Every tag any task has used, alphabetically, for autocomplete. */
function contextTags(tasks: Task[]): string[] {
  const tags = tasks.flatMap((task) =>
    task.contexts.length > 0
      ? task.contexts
      : task.context === null
        ? []
        : [task.context],
  );
  return [...new Set(tags)].sort((left, right) => left.localeCompare(right));
}

/** Every person a waiting-for item names, alphabetically. */
function delegateNames(tasks: Task[]): string[] {
  const names = tasks.flatMap((task) =>
    task.delegatedTo === null ? [] : [task.delegatedTo],
  );
  return [...new Set(names)].sort((left, right) => left.localeCompare(right));
}

/** Oldest captured first: the clarify panel works the inbox from the front. */
function oldestFirst(tasks: Task[]): Task[] {
  return [...tasks].sort((left, right) =>
    left.createdAt.localeCompare(right.createdAt),
  );
}

function buildDashboard(
  date: string,
  tasks: Task[],
  projects: Project[],
  routines: Routine[],
  scheduledTasks: ScheduledTask[],
): Dashboard {
  const inbox = oldestFirst(tasks.filter((task) => task.status === "inbox"));
  const waiting = tasks.filter((task) => task.status === "waiting");
  const nextActions = tasks.filter((task) => task.status === "next");
  const activeRoutines = routines.filter((routine) => routine.active);
  const routinesDue = activeRoutines.filter((routine) => routine.progress.due);
  const scheduledTasksDue = scheduledTasks.filter(
    (scheduledTask) => scheduledTask.progress.due,
  );

  return {
    date,
    inbox,
    today: todayTasks(tasks, date),
    waiting,
    nextActions,
    routines: activeRoutines,
    routinesDue,
    scheduledTasks,
    scheduledTasksDue,
    contextTags: contextTags(tasks),
    delegates: delegateNames(tasks),
    counts: {
      inbox: inbox.length,
      next: nextActions.length,
      waiting: waiting.length,
      someday: tasks.filter((task) => task.status === "someday").length,
      activeProjects: projects.length,
      routinesDue: routinesDue.length,
      scheduledTasksDue: scheduledTasksDue.length,
    },
    review: {
      projectsWithoutNextAction: stalledProjects(projects, tasks),
    },
  };
}

/** The today, review and capture panels' single read. */
export function createDashboardRoute(
  tasks: TaskStore,
  projects: ProjectStore,
  routines: RoutineStore,
  scheduledTasks: ScheduledTaskStore,
): Hono {
  return new Hono().get(
    "/",
    zValidator("query", dateQuerySchema),
    async (c) => {
      const userId = getUser(c).id;
      const date = requestedDate(c.req.valid("query").date);
      const [allTasks, activeProjects, allRoutines, allScheduledTasks] =
        await Promise.all([
          tasks.list(userId),
          projects.list(userId, "active"),
          routines.list(userId, date),
          scheduledTasks.list(userId, date),
        ]);
      return c.json(
        dashboardSchema.parse(
          buildDashboard(
            date,
            allTasks,
            activeProjects,
            allRoutines,
            allScheduledTasks,
          ),
        ),
      );
    },
  );
}
