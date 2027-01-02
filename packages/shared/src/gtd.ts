import { z } from "zod";
import { dateSchema } from "./date.js";

/**
 * The GTD vocabulary the API and web app share. A task moves through the
 * workflow one status at a time: captured work lands in the inbox, is clarified
 * into a next action, a waiting-for item or a someday/maybe note, and is
 * completed when it is done.
 */
export const taskStatusSchema = z.enum([
  "inbox",
  "next",
  "waiting",
  "someday",
  "done",
]);

export type TaskStatus = z.infer<typeof taskStatusSchema>;

/** A project is an outcome that needs more than one action. */
export const projectStatusSchema = z.enum(["active", "someday", "done"]);

export type ProjectStatus = z.infer<typeof projectStatusSchema>;

/** How often a routine or scheduled task should be worked on. */
const routinePeriodSchema = z.enum(["day", "week", "month", "year"]);

export type RoutinePeriod = z.infer<typeof routinePeriodSchema>;

/**
 * What a routine's cadence counts. Minutes and hours suit "30 minutes every
 * week"; sessions and items suit "3 sessions every week".
 */
const routineUnitSchema = z.enum(["minutes", "hours", "sessions", "items"]);

export type RoutineUnit = z.infer<typeof routineUnitSchema>;

const idSchema = z.number().int().positive();
const optionalIdSchema = idSchema.nullable().optional();
const optionalDateSchema = dateSchema.nullable().optional();

const titleSchema = z.string().trim().min(1, "A title is required").max(200);
const notesSchema = z.string().trim().max(10_000).nullable();

/** One context tag such as `@home` or `@Byen`. */
const contextTagSchema = z.string().trim().min(1).max(100);

/** A local wall-clock time in `HH:MM` form, used by calendar items. */
const wallTimeSchema = z
  .string()
  .regex(/^([01]\d|2[0-3]):[0-5]\d$/, "Expected an HH:MM time");

const areaSchema = z.object({
  id: idSchema,
  name: z.string(),
  description: z.string().nullable(),
  position: z.number().int(),
  createdAt: z.string().datetime(),
  updatedAt: z.string().datetime(),
});

export type Area = z.infer<typeof areaSchema>;

export const areaCreateSchema = z.object({
  name: titleSchema,
  description: notesSchema.optional(),
  position: z.number().int().min(0).max(10_000).optional(),
});

export type AreaCreate = z.infer<typeof areaCreateSchema>;

export const areaUpdateSchema = z
  .object({
    name: titleSchema.optional(),
    description: notesSchema.optional(),
    position: z.number().int().min(0).max(10_000).optional(),
  })
  .refine(
    (value) => Object.values(value).some((entry) => entry !== undefined),
    {
      message: "Provide at least one field",
    },
  );

export type AreaUpdate = z.infer<typeof areaUpdateSchema>;

export const projectSchema = z.object({
  id: idSchema,
  name: z.string(),
  outcome: z.string().nullable(),
  status: projectStatusSchema,
  areaId: idSchema.nullable(),
  dueDate: dateSchema.nullable(),
  createdAt: z.string().datetime(),
  updatedAt: z.string().datetime(),
});

export type Project = z.infer<typeof projectSchema>;

export const projectCreateSchema = z.object({
  name: titleSchema,
  outcome: notesSchema.optional(),
  status: projectStatusSchema.default("active"),
  areaId: optionalIdSchema,
  dueDate: optionalDateSchema,
});

export type ProjectCreate = z.infer<typeof projectCreateSchema>;

export const projectUpdateSchema = z
  .object({
    name: titleSchema.optional(),
    outcome: notesSchema.optional(),
    status: projectStatusSchema.optional(),
    areaId: optionalIdSchema,
    dueDate: optionalDateSchema,
  })
  .refine(
    (value) => Object.values(value).some((entry) => entry !== undefined),
    {
      message: "Provide at least one field",
    },
  );

export type ProjectUpdate = z.infer<typeof projectUpdateSchema>;

export const taskSchema = z.object({
  id: idSchema,
  title: z.string(),
  notes: z.string().nullable(),
  status: taskStatusSchema,
  /** The first context tag, kept for clients that predate multiple tags. */
  context: z.string().nullable(),
  /** Every context tag on the task, such as `["@home", "@phone"]`. */
  contexts: z.array(z.string()),
  /** The person a waiting-for item was delegated to. */
  delegatedTo: z.string().nullable(),
  projectId: idSchema.nullable(),
  areaId: idSchema.nullable(),
  dueDate: dateSchema.nullable(),
  scheduledDate: dateSchema.nullable(),
  /** The local wall-clock time of a calendar item. */
  scheduledTime: wallTimeSchema.nullable(),
  completedAt: z.string().datetime().nullable(),
  createdAt: z.string().datetime(),
  updatedAt: z.string().datetime(),
});

export type Task = z.infer<typeof taskSchema>;

export const taskCreateSchema = z.object({
  title: titleSchema,
  notes: notesSchema.optional(),
  status: taskStatusSchema.default("inbox"),
  context: contextTagSchema.nullable().optional(),
  contexts: z.array(contextTagSchema).max(20).optional(),
  delegatedTo: z.string().trim().max(200).nullable().optional(),
  projectId: optionalIdSchema,
  areaId: optionalIdSchema,
  dueDate: optionalDateSchema,
  scheduledDate: optionalDateSchema,
  scheduledTime: wallTimeSchema.nullable().optional(),
});

export type TaskCreate = z.infer<typeof taskCreateSchema>;

export const taskUpdateSchema = z
  .object({
    title: titleSchema.optional(),
    notes: notesSchema.optional(),
    status: taskStatusSchema.optional(),
    context: contextTagSchema.nullable().optional(),
    contexts: z.array(contextTagSchema).max(20).optional(),
    delegatedTo: z.string().trim().max(200).nullable().optional(),
    projectId: optionalIdSchema,
    areaId: optionalIdSchema,
    dueDate: optionalDateSchema,
    scheduledDate: optionalDateSchema,
    scheduledTime: wallTimeSchema.nullable().optional(),
  })
  .refine(
    (value) => Object.values(value).some((entry) => entry !== undefined),
    {
      message: "Provide at least one field",
    },
  );

export type TaskUpdate = z.infer<typeof taskUpdateSchema>;

/** The effort a routine has accumulated in the period around a date. */
const routineProgressSchema = z.object({
  periodStart: dateSchema,
  periodEnd: dateSchema,
  amount: z.number(),
  target: z.number().positive(),
  /** How much of the target is still missing; never negative. */
  remaining: z.number(),
  complete: z.boolean(),
  /** Not complete and the current period is under way. */
  due: z.boolean(),
  /** The most recent date any effort was logged, or null before the first log. */
  lastActivityDate: dateSchema.nullable(),
  /**
   * How overdue the routine is when the current period has no activity. It is
   * at least 100 and grows by 100 for every further period without effort.
   */
  overduePercent: z.number(),
});

export type RoutineProgress = z.infer<typeof routineProgressSchema>;

export const routineSchema = z.object({
  id: idSchema,
  title: z.string(),
  notes: z.string().nullable(),
  cadenceAmount: z.number().positive(),
  cadenceUnit: routineUnitSchema,
  /** How many periods one cadence window spans, such as every 2 weeks. */
  cadenceEvery: z.number().int().positive(),
  cadencePeriod: routinePeriodSchema,
  areaId: idSchema.nullable(),
  projectId: idSchema.nullable(),
  active: z.boolean(),
  /** When the shared routine timer was started, or null while it is stopped. */
  timerStartedAt: z.string().datetime().nullable(),
  progress: routineProgressSchema,
  createdAt: z.string().datetime(),
  updatedAt: z.string().datetime(),
});

export type Routine = z.infer<typeof routineSchema>;

export const routineCreateSchema = z.object({
  title: titleSchema,
  notes: notesSchema.optional(),
  cadenceAmount: z.number().positive().max(100_000),
  cadenceUnit: routineUnitSchema.default("minutes"),
  cadenceEvery: z.number().int().positive().max(100).default(1),
  cadencePeriod: routinePeriodSchema.default("week"),
  areaId: optionalIdSchema,
  projectId: optionalIdSchema,
  active: z.boolean().optional(),
});

export type RoutineCreate = z.infer<typeof routineCreateSchema>;

export const routineUpdateSchema = z
  .object({
    title: titleSchema.optional(),
    notes: notesSchema.optional(),
    cadenceAmount: z.number().positive().max(100_000).optional(),
    cadenceUnit: routineUnitSchema.optional(),
    cadenceEvery: z.number().int().positive().max(100).optional(),
    cadencePeriod: routinePeriodSchema.optional(),
    areaId: optionalIdSchema,
    projectId: optionalIdSchema,
    active: z.boolean().optional(),
  })
  .refine(
    (value) => Object.values(value).some((entry) => entry !== undefined),
    {
      message: "Provide at least one field",
    },
  );

export type RoutineUpdate = z.infer<typeof routineUpdateSchema>;

export const routineLogSchema = z.object({
  id: idSchema,
  routineId: idSchema,
  date: dateSchema,
  amount: z.number().positive(),
  note: z.string().nullable(),
  createdAt: z.string().datetime(),
});

export type RoutineLog = z.infer<typeof routineLogSchema>;

export const routineLogCreateSchema = z.object({
  date: dateSchema.optional(),
  amount: z.number().positive().max(100_000),
  note: z.string().trim().max(1_000).nullable().optional(),
});

export type RoutineLogCreate = z.infer<typeof routineLogCreateSchema>;

/** The completion state of a scheduled task in its current rolling period. */
const scheduledTaskProgressSchema = z.object({
  periodStart: dateSchema,
  periodEnd: dateSchema,
  /** Done at least once inside the current period. */
  completed: z.boolean(),
  /** Not completed and the current period is under way. */
  due: z.boolean(),
  /** The most recent date the task was completed, or null before its first completion. */
  lastCompletedDate: dateSchema.nullable(),
  /**
   * How overdue the task is when the current period has no completion. It is
   * at least 100 and grows by 100 for every further period without a completion.
   */
  overduePercent: z.number(),
});

export type ScheduledTaskProgress = z.infer<typeof scheduledTaskProgressSchema>;

/** A task that is done once every cadence, such as "once every week". */
export const scheduledTaskSchema = z.object({
  id: idSchema,
  title: z.string(),
  notes: z.string().nullable(),
  cadenceEvery: z.number().int().positive(),
  cadencePeriod: routinePeriodSchema,
  /** The built-in review task is editable but cannot be deleted. */
  builtIn: z.boolean(),
  progress: scheduledTaskProgressSchema,
  createdAt: z.string().datetime(),
  updatedAt: z.string().datetime(),
});

export type ScheduledTask = z.infer<typeof scheduledTaskSchema>;

export const scheduledTaskCreateSchema = z.object({
  title: titleSchema,
  notes: notesSchema.optional(),
  cadenceEvery: z.number().int().positive().max(100).default(1),
  cadencePeriod: routinePeriodSchema.default("week"),
});

export type ScheduledTaskCreate = z.infer<typeof scheduledTaskCreateSchema>;

export const scheduledTaskUpdateSchema = z
  .object({
    title: titleSchema.optional(),
    notes: notesSchema.optional(),
    cadenceEvery: z.number().int().positive().max(100).optional(),
    cadencePeriod: routinePeriodSchema.optional(),
  })
  .refine(
    (value) => Object.values(value).some((entry) => entry !== undefined),
    {
      message: "Provide at least one field",
    },
  );

export type ScheduledTaskUpdate = z.infer<typeof scheduledTaskUpdateSchema>;

/** One date on which a scheduled task was completed. */
export const scheduledTaskCompletionSchema = z.object({
  id: idSchema,
  scheduledTaskId: idSchema,
  date: dateSchema,
  createdAt: z.string().datetime(),
});

export type ScheduledTaskCompletion = z.infer<
  typeof scheduledTaskCompletionSchema
>;

export const scheduledTaskCompletionCreateSchema = z.object({
  date: dateSchema.optional(),
});

export type ScheduledTaskCompletionCreate = z.infer<
  typeof scheduledTaskCompletionCreateSchema
>;

export const deletedSchema = z.object({ deleted: z.literal(true) });
export type Deleted = z.infer<typeof deletedSchema>;

export const areaListSchema = z.object({ areas: z.array(areaSchema) });
export type AreaList = z.infer<typeof areaListSchema>;

export const projectListSchema = z.object({ projects: z.array(projectSchema) });
export type ProjectList = z.infer<typeof projectListSchema>;

export const taskListSchema = z.object({ tasks: z.array(taskSchema) });
export type TaskList = z.infer<typeof taskListSchema>;

export const routineListSchema = z.object({ routines: z.array(routineSchema) });
export type RoutineList = z.infer<typeof routineListSchema>;

export const scheduledTaskListSchema = z.object({
  scheduledTasks: z.array(scheduledTaskSchema),
});
export type ScheduledTaskList = z.infer<typeof scheduledTaskListSchema>;

export const dashboardSchema = z.object({
  date: dateSchema,
  inbox: z.array(taskSchema),
  today: z.array(taskSchema),
  waiting: z.array(taskSchema),
  nextActions: z.array(taskSchema),
  routines: z.array(routineSchema),
  routinesDue: z.array(routineSchema),
  scheduledTasks: z.array(scheduledTaskSchema),
  scheduledTasksDue: z.array(scheduledTaskSchema),
  /** Every context tag already used, for the clarify autocomplete. */
  contextTags: z.array(z.string()),
  /** Every person a waiting-for item is assigned to, for autocomplete. */
  delegates: z.array(z.string()),
  counts: z.object({
    inbox: z.number().int(),
    next: z.number().int(),
    waiting: z.number().int(),
    someday: z.number().int(),
    activeProjects: z.number().int(),
    routinesDue: z.number().int(),
    scheduledTasksDue: z.number().int(),
  }),
  review: z.object({
    projectsWithoutNextAction: z.array(projectSchema),
  }),
});

export type Dashboard = z.infer<typeof dashboardSchema>;

const adminUserSchema = z.object({
  id: idSchema,
  role: z.enum(["admin", "member"]),
  timezone: z.string().nullable(),
  createdAt: z.string().datetime(),
});

export const adminUserListSchema = z.object({
  users: z.array(adminUserSchema),
});

export type AdminUserList = z.infer<typeof adminUserListSchema>;
