import {
  dashboardSchema,
  type Dashboard,
  type Project,
  type Routine,
  type Task,
} from "@relentless-groove/shared";
import { Hono } from "hono";
import { getUser } from "../auth/middleware.js";
import type { ProjectStore, RoutineStore, TaskStore } from "../gtd/stores.js";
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

function buildDashboard(
  date: string,
  tasks: Task[],
  projects: Project[],
  routines: Routine[],
): Dashboard {
  const inbox = tasks.filter((task) => task.status === "inbox");
  const waiting = tasks.filter((task) => task.status === "waiting");
  const routinesDue = routines.filter(
    (routine) => routine.active && routine.progress.due,
  );

  return {
    date,
    inbox,
    today: todayTasks(tasks, date),
    waiting,
    routinesDue,
    counts: {
      inbox: inbox.length,
      next: tasks.filter((task) => task.status === "next").length,
      waiting: waiting.length,
      someday: tasks.filter((task) => task.status === "someday").length,
      activeProjects: projects.length,
      routinesDue: routinesDue.length,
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
): Hono {
  return new Hono().get(
    "/",
    zValidator("query", dateQuerySchema),
    async (c) => {
      const userId = getUser(c).id;
      const date = requestedDate(c.req.valid("query").date);
      const [allTasks, activeProjects, allRoutines] = await Promise.all([
        tasks.list(userId),
        projects.list(userId, "active"),
        routines.list(userId, date),
      ]);
      return c.json(
        dashboardSchema.parse(
          buildDashboard(date, allTasks, activeProjects, allRoutines),
        ),
      );
    },
  );
}
