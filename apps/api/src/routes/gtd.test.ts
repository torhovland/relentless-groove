import { beforeAll, describe, expect, it } from "bun:test";
import type { UserRole } from "@relentless-groove/shared";
import type { AuthProvider } from "../auth/provider.js";
import { createApp } from "../index.js";
import type { StoredUser, UserStore } from "../users/store.js";
import { apiRequest } from "../testFixtures/request.js";
import {
  memoryAreaStore,
  memoryProjectStore,
  memoryRoutineStore,
  memoryScheduledTaskStore,
  memoryTaskStore,
} from "../testFixtures/memoryStores.js";

const authProvider: AuthProvider = {
  verify: () => Promise.resolve({ sub: "auth0|person-123" }),
};

function userStoreWithRole(role: UserRole): UserStore {
  const user: StoredUser = {
    id: 1,
    sub: "auth0|person-123",
    role,
    timezone: null,
    createdAt: new Date(0),
  };
  return {
    ensureUser: () => Promise.resolve(user),
    getById: () => Promise.resolve(user),
    updateSettings: () => Promise.resolve(user),
    listUsers: () => Promise.resolve([user]),
    deleteUser: () => Promise.resolve(),
  };
}

let app: ReturnType<typeof createApp>;

beforeAll(() => {
  app = createApp({
    authProvider,
    userStore: userStoreWithRole("admin"),
    areaStore: memoryAreaStore(),
    projectStore: memoryProjectStore(),
    taskStore: memoryTaskStore(),
    routineStore: memoryRoutineStore(),
    scheduledTaskStore: memoryScheduledTaskStore(),
  });
});

async function request(
  path: string,
  init: RequestInit = {},
): Promise<Response> {
  return await app.fetch(
    apiRequest(`http://localhost${path}`, {
      ...init,
      headers: {
        ...init.headers,
        authorization: "Bearer test-token",
        "content-type": "application/json",
      },
    }),
  );
}

describe("tasks", () => {
  it("captures a task in the inbox and clarifies it into a next action", async () => {
    const created = await request("/api/tasks", {
      method: "POST",
      body: JSON.stringify({ title: "Buy milk" }),
    });
    expect(created.status).toBe(201);
    const task = (await created.json()) as { id: number; status: string };
    expect(task.status).toBe("inbox");

    const clarified = await request(`/api/tasks/${task.id}`, {
      method: "PATCH",
      body: JSON.stringify({
        status: "next",
        scheduledDate: "2026-11-27",
      }),
    });
    expect(clarified.status).toBe(200);

    const listed = await request("/api/tasks?status=next");
    const body = (await listed.json()) as { tasks: unknown[] };
    expect(body.tasks).toHaveLength(1);
  });

  it("returns 404 for a task that does not exist", async () => {
    const response = await request("/api/tasks/999", {
      method: "PATCH",
      body: JSON.stringify({ title: "Missing" }),
    });
    expect(response.status).toBe(404);
  });
});

describe("dashboard", () => {
  it("shows today's actions, inbox, and stalled projects", async () => {
    await request("/api/tasks", {
      method: "POST",
      body: JSON.stringify({ title: "Unprocessed note" }),
    });
    await request("/api/projects", {
      method: "POST",
      body: JSON.stringify({ name: "Move house" }),
    });

    const response = await request("/api/dashboard?date=2026-11-27");
    expect(response.status).toBe(200);
    const body = (await response.json()) as {
      today: unknown[];
      scheduledTasks: Array<{ title: string; builtIn: boolean }>;
      counts: {
        inbox: number;
        next: number;
        activeProjects: number;
        scheduledTasksDue: number;
      };
      review: { projectsWithoutNextAction: unknown[] };
    };
    expect(body.today).toHaveLength(1);
    expect(body.counts.inbox).toBe(1);
    expect(body.counts.next).toBe(1);
    expect(body.counts.activeProjects).toBe(1);
    expect(body.counts.scheduledTasksDue).toBe(1);
    expect(
      body.scheduledTasks.some(
        (task) => task.title === "Review" && task.builtIn,
      ),
    ).toBe(true);
    expect(body.review.projectsWithoutNextAction).toHaveLength(1);
  });
});

describe("routines", () => {
  it("tracks 30 minutes every week and completes when the target is met", async () => {
    const created = await request("/api/routines?date=2026-11-27", {
      method: "POST",
      body: JSON.stringify({
        title: "Study Spanish",
        cadenceAmount: 30,
        cadenceUnit: "minutes",
        cadencePeriod: "week",
      }),
    });
    expect(created.status).toBe(201);
    const routine = (await created.json()) as { id: number };
    expect(routine.id).toBe(1);

    await request(`/api/routines/${routine.id}/logs?date=2026-11-27`, {
      method: "POST",
      body: JSON.stringify({ amount: 15 }),
    });

    const partial = await request("/api/routines?date=2026-11-27");
    const partialBody = (await partial.json()) as {
      routines: Array<{ progress: { amount: number; complete: boolean } }>;
    };
    expect(partialBody.routines[0]?.progress.amount).toBe(15);
    expect(partialBody.routines[0]?.progress.complete).toBe(false);

    await request(`/api/routines/${routine.id}/logs?date=2026-11-27`, {
      method: "POST",
      body: JSON.stringify({ amount: 15 }),
    });

    const complete = await request("/api/routines?date=2026-11-27");
    const completeBody = (await complete.json()) as {
      routines: Array<{ progress: { amount: number; complete: boolean } }>;
    };
    expect(completeBody.routines[0]?.progress.amount).toBe(30);
    expect(completeBody.routines[0]?.progress.complete).toBe(true);

    const logs = await request(`/api/routines/${routine.id}/logs`);
    const logsBody = (await logs.json()) as { logs: unknown[] };
    expect(logsBody.logs).toHaveLength(2);
  });
});

describe("scheduled tasks", () => {
  it("creates the built-in review task and completes it", async () => {
    const listed = await request("/api/scheduled-tasks?date=2026-11-27");
    expect(listed.status).toBe(200);
    const body = (await listed.json()) as {
      scheduledTasks: Array<{
        id: number;
        title: string;
        builtIn: boolean;
        progress: { completed: boolean; due: boolean };
      }>;
    };
    const review = body.scheduledTasks.find((task) => task.builtIn);
    expect(review?.title).toBe("Review");

    const completed = await request(
      `/api/scheduled-tasks/${review?.id ?? 0}/completions?date=2026-11-27`,
      { method: "POST", body: JSON.stringify({}) },
    );
    expect(completed.status).toBe(201);

    const after = await request("/api/scheduled-tasks?date=2026-11-27");
    const afterBody = (await after.json()) as {
      scheduledTasks: Array<{
        id: number;
        progress: { completed: boolean; due: boolean };
      }>;
    };
    const updated = afterBody.scheduledTasks.find(
      (task) => task.id === review?.id,
    );
    expect(updated?.progress.completed).toBe(true);
    expect(updated?.progress.due).toBe(false);
  });

  it("edits a task, lets it be deleted, and protects the review task", async () => {
    const created = await request("/api/scheduled-tasks?date=2026-11-27", {
      method: "POST",
      body: JSON.stringify({
        title: "Water the plants",
        cadenceEvery: 2,
        cadencePeriod: "month",
      }),
    });
    expect(created.status).toBe(201);
    const task = (await created.json()) as {
      id: number;
      builtIn: boolean;
      cadenceEvery: number;
    };
    expect(task.builtIn).toBe(false);
    expect(task.cadenceEvery).toBe(2);

    const updated = await request(
      `/api/scheduled-tasks/${task.id}?date=2026-11-27`,
      {
        method: "PATCH",
        body: JSON.stringify({
          title: "Water the garden",
          cadencePeriod: "week",
        }),
      },
    );
    expect(updated.status).toBe(200);
    expect(await updated.json()).toMatchObject({
      title: "Water the garden",
      cadencePeriod: "week",
    });

    const listed = await request("/api/scheduled-tasks?date=2026-11-27");
    const listBody = (await listed.json()) as {
      scheduledTasks: Array<{ id: number; builtIn: boolean }>;
    };
    const review = listBody.scheduledTasks.find((entry) => entry.builtIn);
    const protectedDelete = await request(
      `/api/scheduled-tasks/${review?.id ?? 0}`,
      { method: "DELETE" },
    );
    expect(protectedDelete.status).toBe(403);

    const deleted = await request(`/api/scheduled-tasks/${task.id}`, {
      method: "DELETE",
    });
    expect(deleted.status).toBe(200);
  });
});

describe("admin", () => {
  it("lists accounts for the admin", async () => {
    const response = await request("/api/admin/users");
    expect(response.status).toBe(200);
    const body = (await response.json()) as { users: unknown[] };
    expect(body.users).toHaveLength(1);
  });

  it("rejects a member", async () => {
    const memberApp = createApp({
      authProvider,
      userStore: userStoreWithRole("member"),
    });
    const response = await memberApp.fetch(
      apiRequest("http://localhost/api/admin/users", {
        headers: { authorization: "Bearer test-token" },
      }),
    );
    expect(response.status).toBe(403);
  });
});

describe("clarification", () => {
  it("stores contexts, a delegate and a calendar time", async () => {
    const created = await request("/api/tasks", {
      method: "POST",
      body: JSON.stringify({ title: "Buy coffee" }),
    });
    const task = (await created.json()) as { id: number };

    const updated = await request(`/api/tasks/${task.id}`, {
      method: "PATCH",
      body: JSON.stringify({
        status: "waiting",
        delegatedTo: "Kari",
        contexts: ["@Byen", "@Butikken"],
        scheduledDate: "2026-11-29",
        scheduledTime: "08:00",
      }),
    });
    expect(updated.status).toBe(200);
    const body = (await updated.json()) as {
      context: string | null;
      contexts: string[];
      delegatedTo: string | null;
      scheduledTime: string | null;
    };
    expect(body).toMatchObject({
      context: "@Byen",
      contexts: ["@Byen", "@Butikken"],
      delegatedTo: "Kari",
      scheduledTime: "08:00",
    });

    const dashboard = await request("/api/dashboard?date=2026-11-29");
    const dashboardBody = (await dashboard.json()) as {
      waiting: Array<{ id: number }>;
      contextTags: string[];
      delegates: string[];
    };
    expect(dashboardBody.waiting.some((entry) => entry.id === task.id)).toBe(
      true,
    );
    expect(dashboardBody.contextTags).toContain("@Butikken");
    expect(dashboardBody.delegates).toContain("Kari");
  });

  it("creates a routine with an interval and exposes it in the dashboard", async () => {
    const created = await request("/api/routines?date=2026-11-29", {
      method: "POST",
      body: JSON.stringify({
        title: "Deep clean",
        cadenceAmount: 60,
        cadenceUnit: "minutes",
        cadenceEvery: 2,
        cadencePeriod: "year",
      }),
    });
    expect(created.status).toBe(201);
    const routine = (await created.json()) as {
      cadenceEvery: number;
      cadencePeriod: string;
      progress: { remaining: number };
    };
    expect(routine.cadenceEvery).toBe(2);
    expect(routine.cadencePeriod).toBe("year");
    expect(routine.progress.remaining).toBe(60);

    const dashboard = await request("/api/dashboard?date=2026-11-29");
    const body = (await dashboard.json()) as {
      routines: Array<{ id: number; cadenceEvery: number }>;
    };
    expect(
      body.routines.some((entry) => entry.cadenceEvery === 2 && entry.id > 0),
    ).toBe(true);
  });
});
