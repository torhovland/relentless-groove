import { Hono } from "hono";
import type { MiddlewareHandler } from "hono";
import { cors } from "hono/cors";
import { enforceApiVersion } from "./apiVersion.js";
import { createAuthProvider } from "./auth/index.js";
import { requireAdmin, requireAuth, requireUser } from "./auth/middleware.js";
import type { AuthProvider } from "./auth/provider.js";
import type {
  AppDependencies,
  ResolvedAppDependencies,
} from "./dependencies.js";
import {
  dbAreaStore,
  dbProjectStore,
  dbRoutineStore,
  dbScheduledTaskStore,
  dbTaskStore,
} from "./gtd/dbStores.js";
import { requestLogger } from "./instrumentation/requestLog.js";
import { withSentry } from "./instrumentation/sentry.js";
import { createAdminUsersRoute } from "./routes/adminUsers.js";
import { createAreasRoute } from "./routes/areas.js";
import { createDashboardRoute } from "./routes/dashboard.js";
import { health } from "./routes/health.js";
import { createMeRoute } from "./routes/me.js";
import { createProjectsRoute } from "./routes/projects.js";
import { createRoutinesRoute } from "./routes/routines.js";
import { createScheduledTasksRoute } from "./routes/scheduledTasks.js";
import { createTasksRoute } from "./routes/tasks.js";
import { dbUserStore } from "./users/store.js";

/**
 * The only `/api` routes reachable without a bearer token. Every other request
 * under `/api` is authenticated before it reaches a handler, so adding,
 * moving, or re-mounting a route can never make it public by accident.
 */
const PUBLIC_API_PATHS: ReadonlySet<string> = new Set(["/api/health"]);

// The provider is created lazily on the first protected request so module
// import stays side-effect-free (mirroring how Sentry is a no-op without a
// DSN). When AUTH0_* env vars are absent, protected routes respond 401 rather
// than crashing at startup.
let cachedAuth: AuthProvider | null = null;

/** Runs `handler` unless the request is one of the allowlisted public paths. */
function unlessPublic(handler: MiddlewareHandler): MiddlewareHandler {
  return async (c, next) =>
    PUBLIC_API_PATHS.has(c.req.path) ? next() : handler(c, next);
}

/** Builds the Hono app. Dependencies are injectable so tests stay DB-free. */
export function createApp(options: AppDependencies = {}): Hono {
  const authProvider =
    options.authProvider ?? (() => (cachedAuth ??= createAuthProvider()));
  const deps: ResolvedAppDependencies = {
    ...options,
    userStore: options.userStore ?? dbUserStore,
    areaStore: options.areaStore ?? dbAreaStore,
    projectStore: options.projectStore ?? dbProjectStore,
    taskStore: options.taskStore ?? dbTaskStore,
    routineStore: options.routineStore ?? dbRoutineStore,
    scheduledTaskStore: options.scheduledTaskStore ?? dbScheduledTaskStore,
  };

  const app = new Hono();

  // The request log line carries the error's name, message and stack, and
  // Sentry captures the failure, so it is reported once with its request id
  // rather than printed here as unstructured text.
  app.onError(() => new Response("Internal Server Error", { status: 500 }));

  // Initialize Sentry and enable distributed tracing + error capture first, so
  // every request below is traced and errors are captured. No-op without a DSN.
  withSentry(app);

  // One JSON line per request, written once the response is known.
  app.use("*", requestLogger());
  app.use(
    "*",
    cors({
      origin: (process.env.CORS_ORIGIN ?? "http://localhost:5173").split(","),
    }),
  );

  const api = new Hono().route("/health", health);

  // Authenticate the whole API by default, then resolve the account behind the
  // token, and allow only the listed paths through without either.
  app.use(
    "/api/*",
    unlessPublic(enforceApiVersion),
    unlessPublic(requireAuth(authProvider)),
    unlessPublic(requireUser(deps.userStore)),
  );

  api.route("/me", createMeRoute(deps.userStore));
  api.route("/areas", createAreasRoute(deps.areaStore));
  api.route("/projects", createProjectsRoute(deps.projectStore));
  api.route("/tasks", createTasksRoute(deps.taskStore));
  api.route("/routines", createRoutinesRoute(deps.routineStore));
  api.route(
    "/scheduled-tasks",
    createScheduledTasksRoute(deps.scheduledTaskStore),
  );
  api.route(
    "/dashboard",
    createDashboardRoute(
      deps.taskStore,
      deps.projectStore,
      deps.routineStore,
      deps.scheduledTaskStore,
    ),
  );

  api.use("/admin/*", requireAdmin());
  api.route("/admin/users", createAdminUsersRoute(deps.userStore));

  app.route("/api", api);
  return app;
}
