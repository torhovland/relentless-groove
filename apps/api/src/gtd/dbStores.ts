import type { Routine } from "@relentless-groove/shared";
import { and, asc, desc, eq, isNull, sql } from "drizzle-orm";
import { db, type DbExecutor } from "../db/index.js";
import {
  areas,
  projects,
  routineLogs,
  routines,
  scheduledTaskCompletions,
  scheduledTasks,
  tasks,
  type NewAreaRow,
  type NewProjectRow,
  type NewRoutineRow,
  type NewScheduledTaskRow,
  type NewTaskRow,
} from "../db/schema.js";
import {
  toArea,
  toProject,
  toRoutine,
  toRoutineLog,
  toScheduledTask,
  toScheduledTaskCompletion,
  toTask,
} from "./serialize.js";
import type {
  AreaStore,
  ProjectStore,
  RoutineStore,
  ScheduledTaskStore,
  TaskFilter,
  TaskStore,
} from "./stores.js";
import { timerElapsedMinutes } from "./timer.js";

/** Reads one owned routine with its logs, or null when it does not exist. */
async function loadRoutine(
  executor: DbExecutor,
  userId: number,
  routineId: number,
  today: string,
): Promise<Routine | null> {
  const [row] = await executor
    .select()
    .from(routines)
    .where(and(eq(routines.id, routineId), eq(routines.userId, userId)))
    .limit(1);
  if (!row) {
    return null;
  }
  const logs = await executor
    .select()
    .from(routineLogs)
    .where(eq(routineLogs.routineId, routineId));
  return toRoutine(row, logs, today);
}

/**
 * The tag list a task write means. A client that predates multiple tags sends
 * only `context`; a current client sends `contexts`, and the first tag is
 * mirrored into `context` so both readers see the same value.
 */
function writtenContexts(input: {
  context?: string | null | undefined;
  contexts?: string[] | undefined;
}): string[] | undefined {
  if (input.contexts !== undefined) {
    return input.contexts;
  }
  if (input.context === undefined) {
    return undefined;
  }
  return input.context === null || input.context === "" ? [] : [input.context];
}

export const dbAreaStore: AreaStore = {
  async list(userId) {
    const rows = await db
      .select()
      .from(areas)
      .where(eq(areas.userId, userId))
      .orderBy(asc(areas.position), asc(areas.id));
    return rows.map(toArea);
  },

  async create(userId, input) {
    const [row] = await db
      .insert(areas)
      .values({
        userId,
        name: input.name,
        description: input.description ?? null,
        position: input.position ?? 0,
      })
      .returning();
    if (!row) {
      throw new Error("failed to create the area");
    }
    return toArea(row);
  },

  async update(userId, id, input) {
    const values: Partial<NewAreaRow> = { updatedAt: new Date() };
    if (input.name !== undefined) values.name = input.name;
    if (input.description !== undefined) {
      values.description = input.description;
    }
    if (input.position !== undefined) values.position = input.position;

    const [row] = await db
      .update(areas)
      .set(values)
      .where(and(eq(areas.id, id), eq(areas.userId, userId)))
      .returning();
    return row ? toArea(row) : null;
  },

  async remove(userId, id) {
    const removed = await db
      .delete(areas)
      .where(and(eq(areas.id, id), eq(areas.userId, userId)))
      .returning({ id: areas.id });
    return removed.length > 0;
  },
};

export const dbProjectStore: ProjectStore = {
  async list(userId, status) {
    const rows = await db
      .select()
      .from(projects)
      .where(
        status === undefined
          ? eq(projects.userId, userId)
          : and(eq(projects.userId, userId), eq(projects.status, status)),
      )
      .orderBy(asc(projects.status), asc(projects.name));
    return rows.map(toProject);
  },

  async create(userId, input) {
    const [row] = await db
      .insert(projects)
      .values({
        userId,
        name: input.name,
        outcome: input.outcome ?? null,
        status: input.status,
        areaId: input.areaId ?? null,
        dueDate: input.dueDate ?? null,
      })
      .returning();
    if (!row) {
      throw new Error("failed to create the project");
    }
    return toProject(row);
  },

  async update(userId, id, input) {
    const values: Partial<NewProjectRow> = { updatedAt: new Date() };
    if (input.name !== undefined) values.name = input.name;
    if (input.outcome !== undefined) values.outcome = input.outcome;
    if (input.status !== undefined) values.status = input.status;
    if (input.areaId !== undefined) values.areaId = input.areaId;
    if (input.dueDate !== undefined) values.dueDate = input.dueDate;

    const [row] = await db
      .update(projects)
      .set(values)
      .where(and(eq(projects.id, id), eq(projects.userId, userId)))
      .returning();
    return row ? toProject(row) : null;
  },

  async remove(userId, id) {
    const removed = await db
      .delete(projects)
      .where(and(eq(projects.id, id), eq(projects.userId, userId)))
      .returning({ id: projects.id });
    return removed.length > 0;
  },
};

export const dbTaskStore: TaskStore = {
  async list(userId, filter: TaskFilter = {}) {
    const conditions = [eq(tasks.userId, userId)];
    if (filter.status !== undefined) {
      conditions.push(eq(tasks.status, filter.status));
    }
    if (filter.projectId !== undefined) {
      conditions.push(eq(tasks.projectId, filter.projectId));
    }
    if (filter.areaId !== undefined) {
      conditions.push(eq(tasks.areaId, filter.areaId));
    }

    const rows = await db
      .select()
      .from(tasks)
      .where(and(...conditions))
      .orderBy(
        sql`${tasks.dueDate} asc nulls last`,
        sql`${tasks.scheduledDate} asc nulls last`,
        desc(tasks.createdAt),
      );
    return rows.map(toTask);
  },

  async create(userId, input) {
    const contexts = writtenContexts(input) ?? [];
    const [row] = await db
      .insert(tasks)
      .values({
        userId,
        title: input.title,
        notes: input.notes ?? null,
        status: input.status,
        context: contexts[0] ?? null,
        contexts,
        delegatedTo: input.delegatedTo ?? null,
        projectId: input.projectId ?? null,
        areaId: input.areaId ?? null,
        dueDate: input.dueDate ?? null,
        scheduledDate: input.scheduledDate ?? null,
        scheduledTime: input.scheduledTime ?? null,
        completedAt: input.status === "done" ? new Date() : null,
      })
      .returning();
    if (!row) {
      throw new Error("failed to create the task");
    }
    return toTask(row);
  },

  async update(userId, id, input) {
    const values: Partial<NewTaskRow> = { updatedAt: new Date() };
    if (input.title !== undefined) values.title = input.title;
    if (input.notes !== undefined) values.notes = input.notes;
    if (input.contexts !== undefined || input.context !== undefined) {
      const contexts = writtenContexts(input) ?? [];
      values.contexts = contexts;
      values.context = contexts[0] ?? null;
    }
    if (input.delegatedTo !== undefined) {
      values.delegatedTo = input.delegatedTo;
    }
    if (input.projectId !== undefined) values.projectId = input.projectId;
    if (input.areaId !== undefined) values.areaId = input.areaId;
    if (input.dueDate !== undefined) values.dueDate = input.dueDate;
    if (input.scheduledDate !== undefined) {
      values.scheduledDate = input.scheduledDate;
    }
    if (input.scheduledTime !== undefined) {
      values.scheduledTime = input.scheduledTime;
    }
    if (input.status !== undefined) {
      values.status = input.status;
      values.completedAt = input.status === "done" ? new Date() : null;
    }

    const [row] = await db
      .update(tasks)
      .set(values)
      .where(and(eq(tasks.id, id), eq(tasks.userId, userId)))
      .returning();
    return row ? toTask(row) : null;
  },

  async remove(userId, id) {
    const removed = await db
      .delete(tasks)
      .where(and(eq(tasks.id, id), eq(tasks.userId, userId)))
      .returning({ id: tasks.id });
    return removed.length > 0;
  },
};

export const dbRoutineStore: RoutineStore = {
  async list(userId, today) {
    const rows = await db
      .select()
      .from(routines)
      .where(eq(routines.userId, userId))
      .orderBy(desc(routines.active), asc(routines.title));
    const logs = await db
      .select()
      .from(routineLogs)
      .where(eq(routineLogs.userId, userId));

    return rows.map((row) =>
      toRoutine(
        row,
        logs.filter((log) => log.routineId === row.id),
        today,
      ),
    );
  },

  async create(userId, input, today) {
    const [row] = await db
      .insert(routines)
      .values({
        userId,
        title: input.title,
        notes: input.notes ?? null,
        cadenceAmount: input.cadenceAmount,
        cadenceUnit: input.cadenceUnit,
        cadenceEvery: input.cadenceEvery,
        cadencePeriod: input.cadencePeriod,
        areaId: input.areaId ?? null,
        projectId: input.projectId ?? null,
        active: input.active ?? true,
      })
      .returning();
    if (!row) {
      throw new Error("failed to create the routine");
    }
    return toRoutine(row, [], today);
  },

  async update(userId, id, input, today) {
    const values: Partial<NewRoutineRow> = { updatedAt: new Date() };
    if (input.title !== undefined) values.title = input.title;
    if (input.notes !== undefined) values.notes = input.notes;
    if (input.cadenceAmount !== undefined) {
      values.cadenceAmount = input.cadenceAmount;
    }
    if (input.cadenceUnit !== undefined) {
      values.cadenceUnit = input.cadenceUnit;
    }
    if (input.cadenceEvery !== undefined) {
      values.cadenceEvery = input.cadenceEvery;
    }
    if (input.cadencePeriod !== undefined) {
      values.cadencePeriod = input.cadencePeriod;
    }
    if (input.areaId !== undefined) values.areaId = input.areaId;
    if (input.projectId !== undefined) values.projectId = input.projectId;
    if (input.active !== undefined) values.active = input.active;

    const [row] = await db
      .update(routines)
      .set(values)
      .where(and(eq(routines.id, id), eq(routines.userId, userId)))
      .returning();
    if (!row) {
      return null;
    }
    const logs = await db
      .select()
      .from(routineLogs)
      .where(eq(routineLogs.routineId, row.id));
    return toRoutine(row, logs, today);
  },

  async remove(userId, id) {
    const removed = await db
      .delete(routines)
      .where(and(eq(routines.id, id), eq(routines.userId, userId)))
      .returning({ id: routines.id });
    return removed.length > 0;
  },

  async addLog(userId, routineId, input, today) {
    const [routine] = await db
      .select({ id: routines.id })
      .from(routines)
      .where(and(eq(routines.id, routineId), eq(routines.userId, userId)))
      .limit(1);
    if (!routine) {
      return null;
    }

    const [row] = await db
      .insert(routineLogs)
      .values({
        userId,
        routineId,
        date: input.date ?? today,
        amount: input.amount,
        note: input.note ?? null,
      })
      .returning();
    if (!row) {
      throw new Error("failed to log the routine");
    }
    return toRoutineLog(row);
  },

  async listLogs(userId, routineId) {
    const [routine] = await db
      .select({ id: routines.id })
      .from(routines)
      .where(and(eq(routines.id, routineId), eq(routines.userId, userId)))
      .limit(1);
    if (!routine) {
      return null;
    }

    const rows = await db
      .select()
      .from(routineLogs)
      .where(
        and(
          eq(routineLogs.routineId, routineId),
          eq(routineLogs.userId, userId),
        ),
      )
      .orderBy(desc(routineLogs.date), desc(routineLogs.id));
    return rows.map(toRoutineLog);
  },

  async startTimer(userId, routineId, today) {
    const now = new Date();
    const [row] = await db
      .update(routines)
      .set({ timerStartedAt: now, updatedAt: now })
      .where(
        and(
          eq(routines.id, routineId),
          eq(routines.userId, userId),
          isNull(routines.timerStartedAt),
        ),
      )
      .returning();
    if (!row) {
      return loadRoutine(db, userId, routineId, today);
    }
    const logs = await db
      .select()
      .from(routineLogs)
      .where(eq(routineLogs.routineId, routineId));
    return toRoutine(row, logs, today);
  },

  async stopTimer(userId, routineId, today) {
    const now = new Date();
    const stopped = await db.transaction(async (tx) => {
      const [row] = await tx
        .select()
        .from(routines)
        .where(and(eq(routines.id, routineId), eq(routines.userId, userId)))
        .for("update")
        .limit(1);
      if (!row || row.timerStartedAt === null) {
        return null;
      }
      const [cleared] = await tx
        .update(routines)
        .set({ timerStartedAt: null, updatedAt: now })
        .where(and(eq(routines.id, routineId), eq(routines.userId, userId)))
        .returning();
      if (!cleared) {
        return null;
      }
      const minutes = timerElapsedMinutes(row.timerStartedAt, now);
      if (minutes > 0) {
        await tx.insert(routineLogs).values({
          userId,
          routineId,
          date: today,
          amount: minutes,
          note: null,
        });
      }
      const logs = await tx
        .select()
        .from(routineLogs)
        .where(eq(routineLogs.routineId, routineId));
      return toRoutine(cleared, logs, today);
    });
    return stopped ?? loadRoutine(db, userId, routineId, today);
  },
};

/** Makes sure the account has its one built-in review scheduled task. */
async function ensureReviewTask(userId: number): Promise<void> {
  await db
    .insert(scheduledTasks)
    .values({
      userId,
      title: "Review",
      cadenceEvery: 1,
      cadencePeriod: "week",
      builtIn: true,
    })
    .onConflictDoNothing();
}

export const dbScheduledTaskStore: ScheduledTaskStore = {
  async list(userId, today) {
    await ensureReviewTask(userId);
    const rows = await db
      .select()
      .from(scheduledTasks)
      .where(eq(scheduledTasks.userId, userId))
      .orderBy(desc(scheduledTasks.builtIn), asc(scheduledTasks.title));
    const completions = await db
      .select()
      .from(scheduledTaskCompletions)
      .where(eq(scheduledTaskCompletions.userId, userId));

    return rows.map((row) =>
      toScheduledTask(
        row,
        completions.filter(
          (completion) => completion.scheduledTaskId === row.id,
        ),
        today,
      ),
    );
  },

  async create(userId, input, today) {
    const [row] = await db
      .insert(scheduledTasks)
      .values({
        userId,
        title: input.title,
        notes: input.notes ?? null,
        cadenceEvery: input.cadenceEvery,
        cadencePeriod: input.cadencePeriod,
        builtIn: false,
      })
      .returning();
    if (!row) {
      throw new Error("failed to create the scheduled task");
    }
    return toScheduledTask(row, [], today);
  },

  async update(userId, id, input, today) {
    const values: Partial<NewScheduledTaskRow> = { updatedAt: new Date() };
    if (input.title !== undefined) values.title = input.title;
    if (input.notes !== undefined) values.notes = input.notes;
    if (input.cadenceEvery !== undefined) {
      values.cadenceEvery = input.cadenceEvery;
    }
    if (input.cadencePeriod !== undefined) {
      values.cadencePeriod = input.cadencePeriod;
    }

    const [row] = await db
      .update(scheduledTasks)
      .set(values)
      .where(and(eq(scheduledTasks.id, id), eq(scheduledTasks.userId, userId)))
      .returning();
    if (!row) {
      return null;
    }
    const completions = await db
      .select()
      .from(scheduledTaskCompletions)
      .where(eq(scheduledTaskCompletions.scheduledTaskId, row.id));
    return toScheduledTask(row, completions, today);
  },

  async remove(userId, id) {
    const [row] = await db
      .select({ builtIn: scheduledTasks.builtIn })
      .from(scheduledTasks)
      .where(and(eq(scheduledTasks.id, id), eq(scheduledTasks.userId, userId)))
      .limit(1);
    if (!row) {
      return "not_found";
    }
    if (row.builtIn) {
      return "protected";
    }
    await db
      .delete(scheduledTasks)
      .where(and(eq(scheduledTasks.id, id), eq(scheduledTasks.userId, userId)));
    return "deleted";
  },

  async addCompletion(userId, scheduledTaskId, input, today) {
    const [scheduledTask] = await db
      .select({ id: scheduledTasks.id })
      .from(scheduledTasks)
      .where(
        and(
          eq(scheduledTasks.id, scheduledTaskId),
          eq(scheduledTasks.userId, userId),
        ),
      )
      .limit(1);
    if (!scheduledTask) {
      return null;
    }

    const [row] = await db
      .insert(scheduledTaskCompletions)
      .values({
        userId,
        scheduledTaskId,
        date: input.date ?? today,
      })
      .returning();
    if (!row) {
      throw new Error("failed to complete the scheduled task");
    }
    return toScheduledTaskCompletion(row);
  },
};
