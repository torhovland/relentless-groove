import {
  boolean,
  check,
  doublePrecision,
  index,
  integer,
  pgTable,
  serial,
  text,
  timestamp,
  uniqueIndex,
} from "drizzle-orm/pg-core";
import { sql, type SQL, type SQLWrapper } from "drizzle-orm";

/** The `created_at`/`updated_at` pair carried by every edited row. */
const timestamps = {
  createdAt: timestamp("created_at", { withTimezone: true })
    .notNull()
    .defaultNow(),
  updatedAt: timestamp("updated_at", { withTimezone: true })
    .notNull()
    .defaultNow(),
};

/** String catalogs stored in a `text` column. */
const USER_ROLES = ["admin", "member"] as const;
const TASK_STATUSES = ["inbox", "next", "waiting", "someday", "done"] as const;
const PROJECT_STATUSES = ["active", "someday", "done"] as const;
const ROUTINE_PERIODS = ["day", "week", "month", "year"] as const;
const ROUTINE_UNITS = ["minutes", "hours", "sessions", "items"] as const;

function sqlInList(column: SQLWrapper, values: readonly string[]): SQL {
  return sql`${column} in (${sql.raw(values.map((value) => `'${value}'`).join(", "))})`;
}

/**
 * An application account, keyed by the auth provider's subject (`sub`). Roles
 * live here rather than in the token so authorisation is owned by the app and
 * survives provider changes (ADR 0006).
 */
export const users = pgTable(
  "users",
  {
    id: serial("id").primaryKey(),
    authSubject: text("auth_subject").notNull().unique(),
    role: text("role", { enum: USER_ROLES }).notNull().default("member"),
    // IANA zone used to display the person's dates; null means device zone.
    timezone: text("timezone"),
    ...timestamps,
  },
  (table) => [check("users_role_check", sqlInList(table.role, USER_ROLES))],
);

export type UserRow = typeof users.$inferSelect;
export type NewUserRow = typeof users.$inferInsert;

/** An ongoing area of focus, such as Health, Work or Home. */
export const areas = pgTable(
  "areas",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    name: text("name").notNull(),
    description: text("description"),
    position: integer("position").notNull().default(0),
    ...timestamps,
  },
  (table) => [index("areas_user_id_idx").on(table.userId)],
);

export type AreaRow = typeof areas.$inferSelect;
export type NewAreaRow = typeof areas.$inferInsert;

/** An outcome that needs more than one action. */
export const projects = pgTable(
  "projects",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    areaId: integer("area_id").references(() => areas.id, {
      onDelete: "set null",
    }),
    name: text("name").notNull(),
    outcome: text("outcome"),
    status: text("status", { enum: PROJECT_STATUSES })
      .notNull()
      .default("active"),
    dueDate: text("due_date"),
    ...timestamps,
  },
  (table) => [
    index("projects_user_id_status_idx").on(table.userId, table.status),
    check("projects_status_check", sqlInList(table.status, PROJECT_STATUSES)),
    check(
      "projects_due_date_check",
      sql`${table.dueDate} is null or length(${table.dueDate}) = 10`,
    ),
  ],
);

export type ProjectRow = typeof projects.$inferSelect;
export type NewProjectRow = typeof projects.$inferInsert;

/**
 * One piece of work. `status` is the GTD workflow state, `contexts` are the
 * optional places or tools ("@home", "@computer") the action needs, and
 * `context` mirrors the first tag for older clients.
 */
export const tasks = pgTable(
  "tasks",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    projectId: integer("project_id").references(() => projects.id, {
      onDelete: "set null",
    }),
    areaId: integer("area_id").references(() => areas.id, {
      onDelete: "set null",
    }),
    title: text("title").notNull(),
    notes: text("notes"),
    status: text("status", { enum: TASK_STATUSES }).notNull().default("inbox"),
    context: text("context"),
    contexts: text("contexts")
      .array()
      .notNull()
      .default(sql`'{}'::text[]`),
    delegatedTo: text("delegated_to"),
    dueDate: text("due_date"),
    scheduledDate: text("scheduled_date"),
    scheduledTime: text("scheduled_time"),
    completedAt: timestamp("completed_at", { withTimezone: true }),
    ...timestamps,
  },
  (table) => [
    index("tasks_user_id_status_idx").on(table.userId, table.status),
    index("tasks_user_id_due_date_idx").on(table.userId, table.dueDate),
    check("tasks_status_check", sqlInList(table.status, TASK_STATUSES)),
    check(
      "tasks_due_date_check",
      sql`${table.dueDate} is null or length(${table.dueDate}) = 10`,
    ),
    check(
      "tasks_scheduled_date_check",
      sql`${table.scheduledDate} is null or length(${table.scheduledDate}) = 10`,
    ),
    check(
      "tasks_scheduled_time_check",
      sql`${table.scheduledTime} is null or ${table.scheduledTime} ~ '^([01][0-9]|2[0-3]):[0-5][0-9]$'`,
    ),
  ],
);

export type TaskRow = typeof tasks.$inferSelect;
export type NewTaskRow = typeof tasks.$inferInsert;

/**
 * A routine that is worked on with a given frequency, such as "30 minutes
 * every week". Progress is the sum of its logs in the current period.
 */
export const routines = pgTable(
  "routines",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    areaId: integer("area_id").references(() => areas.id, {
      onDelete: "set null",
    }),
    projectId: integer("project_id").references(() => projects.id, {
      onDelete: "set null",
    }),
    title: text("title").notNull(),
    notes: text("notes"),
    cadenceAmount: doublePrecision("cadence_amount").notNull(),
    cadenceUnit: text("cadence_unit", { enum: ROUTINE_UNITS })
      .notNull()
      .default("minutes"),
    cadenceEvery: integer("cadence_every").notNull().default(1),
    cadencePeriod: text("cadence_period", { enum: ROUTINE_PERIODS })
      .notNull()
      .default("week"),
    active: boolean("active").notNull().default(true),
    // Server-started timer shared across devices; null while stopped.
    timerStartedAt: timestamp("timer_started_at", { withTimezone: true }),
    ...timestamps,
  },
  (table) => [
    index("routines_user_id_active_idx").on(table.userId, table.active),
    check("routines_cadence_amount_check", sql`${table.cadenceAmount} > 0`),
    check("routines_cadence_every_check", sql`${table.cadenceEvery} > 0`),
    check(
      "routines_cadence_unit_check",
      sqlInList(table.cadenceUnit, ROUTINE_UNITS),
    ),
    check(
      "routines_cadence_period_check",
      sqlInList(table.cadencePeriod, ROUTINE_PERIODS),
    ),
  ],
);

export type RoutineRow = typeof routines.$inferSelect;
export type NewRoutineRow = typeof routines.$inferInsert;

/** One completed effort towards a routine, with the local date it happened. */
export const routineLogs = pgTable(
  "routine_logs",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    routineId: integer("routine_id")
      .notNull()
      .references(() => routines.id, { onDelete: "cascade" }),
    date: text("date").notNull(),
    amount: doublePrecision("amount").notNull(),
    note: text("note"),
    createdAt: timestamp("created_at", { withTimezone: true })
      .notNull()
      .defaultNow(),
  },
  (table) => [
    index("routine_logs_routine_id_date_idx").on(table.routineId, table.date),
    index("routine_logs_user_id_idx").on(table.userId),
    check("routine_logs_date_check", sql`length(${table.date}) = 10`),
    check("routine_logs_amount_check", sql`${table.amount} > 0`),
  ],
);

export type RoutineLogRow = typeof routineLogs.$inferSelect;
export type NewRoutineLogRow = typeof routineLogs.$inferInsert;

/**
 * A task done once every cadence, such as "once every week". The built-in
 * review row is created for each account, can be edited but never deleted.
 */
export const scheduledTasks = pgTable(
  "scheduled_tasks",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    title: text("title").notNull(),
    notes: text("notes"),
    cadenceEvery: integer("cadence_every").notNull().default(1),
    cadencePeriod: text("cadence_period", { enum: ROUTINE_PERIODS })
      .notNull()
      .default("week"),
    builtIn: boolean("built_in").notNull().default(false),
    ...timestamps,
  },
  (table) => [
    index("scheduled_tasks_user_id_idx").on(table.userId),
    uniqueIndex("scheduled_tasks_user_id_built_in_idx")
      .on(table.userId)
      .where(sql`${table.builtIn}`),
    check(
      "scheduled_tasks_cadence_every_check",
      sql`${table.cadenceEvery} > 0`,
    ),
    check(
      "scheduled_tasks_cadence_period_check",
      sqlInList(table.cadencePeriod, ROUTINE_PERIODS),
    ),
  ],
);

export type ScheduledTaskRow = typeof scheduledTasks.$inferSelect;
export type NewScheduledTaskRow = typeof scheduledTasks.$inferInsert;

/** One date on which a scheduled task was completed. */
export const scheduledTaskCompletions = pgTable(
  "scheduled_task_completions",
  {
    id: serial("id").primaryKey(),
    userId: integer("user_id")
      .notNull()
      .references(() => users.id, { onDelete: "cascade" }),
    scheduledTaskId: integer("scheduled_task_id")
      .notNull()
      .references(() => scheduledTasks.id, { onDelete: "cascade" }),
    date: text("date").notNull(),
    createdAt: timestamp("created_at", { withTimezone: true })
      .notNull()
      .defaultNow(),
  },
  (table) => [
    index("scheduled_task_completions_task_id_date_idx").on(
      table.scheduledTaskId,
      table.date,
    ),
    index("scheduled_task_completions_user_id_idx").on(table.userId),
    check(
      "scheduled_task_completions_date_check",
      sql`length(${table.date}) = 10`,
    ),
  ],
);

export type ScheduledTaskCompletionRow =
  typeof scheduledTaskCompletions.$inferSelect;
export type NewScheduledTaskCompletionRow =
  typeof scheduledTaskCompletions.$inferInsert;
