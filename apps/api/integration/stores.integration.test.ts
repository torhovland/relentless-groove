import {
  afterAll,
  beforeAll,
  describe,
  expect,
  it,
  setSystemTime,
} from "bun:test";
import { sql } from "drizzle-orm";
import type {
  AreaStore,
  ProjectStore,
  RoutineStore,
  TaskStore,
} from "../src/gtd/stores.js";
import type { UserStore } from "../src/users/store.js";

/**
 * The database-backed store suite. It talks to a real PostgreSQL database with
 * the migrations applied, and truncates the tables between runs so the
 * assertions do not depend on order or leftovers.
 *
 * CI starts a Postgres service and runs `bun run db:migrate` before this suite.
 * Locally, `bun run db:up` plus `bun run db:migrate` prepares the same schema.
 */
const DATABASE_URL =
  process.env.INTEGRATION_DATABASE_URL ??
  "postgres://groove:groove@localhost:5433/groove";

process.env.DATABASE_URL = DATABASE_URL;
process.env.NODE_ENV = "test";

let db: typeof import("../src/db/index.js").db;
let users: UserStore;
let areas: AreaStore;
let projects: ProjectStore;
let tasks: TaskStore;
let routines: RoutineStore;

beforeAll(async () => {
  ({ db } = await import("../src/db/index.js"));
  ({ dbUserStore: users } = await import("../src/users/store.js"));
  ({
    dbAreaStore: areas,
    dbProjectStore: projects,
    dbTaskStore: tasks,
    dbRoutineStore: routines,
  } = await import("../src/gtd/dbStores.js"));
  await reset();
});

afterAll(async () => {
  await reset();
});

async function reset(): Promise<void> {
  await db.execute(sql`truncate table users restart identity cascade`);
}

describe("database stores", () => {
  it("keeps areas, projects and tasks scoped to the account", async () => {
    const user = await users.ensureUser("auth0|integration");
    const area = await areas.create(user.id, { name: "Health" });
    const project = await projects.create(user.id, {
      name: "Move house",
      status: "active",
      areaId: area.id,
    });

    expect((await areas.list(user.id)).map((row) => row.name)).toEqual([
      "Health",
    ]);

    const task = await tasks.create(user.id, {
      title: "Book a van",
      status: "next",
      projectId: project.id,
      dueDate: "2026-11-27",
    });
    expect(task.status).toBe("next");

    const next = await tasks.list(user.id, {
      status: "next",
      projectId: project.id,
    });
    expect(next.map((row) => row.title)).toEqual(["Book a van"]);

    const completed = await tasks.update(user.id, task.id, {
      status: "done",
    });
    expect(completed?.completedAt).not.toBeNull();

    const other = await users.ensureUser("auth0|someone-else");
    expect(await areas.list(other.id)).toEqual([]);
  });

  it("sums routine effort in the current period", async () => {
    const user = await users.ensureUser("auth0|routine-user");
    const routine = await routines.create(
      user.id,
      {
        title: "Study Spanish",
        cadenceAmount: 30,
        cadenceUnit: "minutes",
        cadenceEvery: 1,
        cadencePeriod: "week",
      },
      "2026-11-27",
    );

    await routines.addLog(user.id, routine.id, { amount: 10 }, "2026-11-27");
    let [stored] = await routines.list(user.id, "2026-11-27");
    expect(stored?.progress.amount).toBe(10);
    expect(stored?.progress.complete).toBe(false);

    await routines.addLog(user.id, routine.id, { amount: 20 }, "2026-11-27");
    [stored] = await routines.list(user.id, "2026-11-27");
    expect(stored?.progress.amount).toBe(30);
    expect(stored?.progress.complete).toBe(true);

    expect(await routines.listLogs(user.id, routine.id)).toHaveLength(2);
  });

  it("shares a routine timer and logs its elapsed time on stop", async () => {
    const user = await users.ensureUser("auth0|timer-user");
    const routine = await routines.create(
      user.id,
      {
        title: "Practice piano",
        cadenceAmount: 30,
        cadenceUnit: "minutes",
        cadenceEvery: 1,
        cadencePeriod: "week",
      },
      "2026-11-27",
    );

    try {
      setSystemTime(new Date("2026-11-27T09:00:00.000Z"));
      const started = await routines.startTimer(
        user.id,
        routine.id,
        "2026-11-27",
      );
      expect(started?.timerStartedAt).toBe("2026-11-27T09:00:00.000Z");
      setSystemTime(new Date("2026-11-27T09:10:00.000Z"));
      const stopped = await routines.stopTimer(
        user.id,
        routine.id,
        "2026-11-27",
      );
      expect(stopped?.timerStartedAt).toBeNull();
      expect(stopped?.progress.amount).toBe(10);
    } finally {
      setSystemTime();
    }
    expect(await routines.listLogs(user.id, routine.id)).toHaveLength(1);
  });

  it("cascades an account deletion through its rows", async () => {
    const user = await users.ensureUser("auth0|deleted-user");
    await areas.create(user.id, { name: "Work" });
    await users.deleteUser("auth0|deleted-user");

    expect(await areas.list(user.id)).toEqual([]);
  });
});
