import type { AuthProvider } from "./auth/provider.js";
import type {
  AreaStore,
  ProjectStore,
  RoutineStore,
  ScheduledTaskStore,
  TaskStore,
} from "./gtd/stores.js";
import type { UserStore } from "./users/store.js";

/**
 * The stores behind the app. Every field is optional: a test supplies only the
 * dependency it exercises and the app factory fills the rest with the
 * production default.
 *
 * The optional fields are typed `T | undefined` on purpose. Under
 * `exactOptionalPropertyTypes` that is what lets a caller forward the whole bag
 * without guarding every property with a conditional spread.
 */
export interface AppDependencies {
  /** Auth provider, or a lazy getter resolved per request. */
  authProvider?: AuthProvider | (() => AuthProvider) | undefined;
  userStore?: UserStore | undefined;
  areaStore?: AreaStore | undefined;
  projectStore?: ProjectStore | undefined;
  taskStore?: TaskStore | undefined;
  routineStore?: RoutineStore | undefined;
  scheduledTaskStore?: ScheduledTaskStore | undefined;
}

/**
 * `AppDependencies` with every store resolved once by `createApp`, so each
 * route receives the same context and never has to pick a default store.
 */
export interface ResolvedAppDependencies extends AppDependencies {
  userStore: UserStore;
  areaStore: AreaStore;
  projectStore: ProjectStore;
  taskStore: TaskStore;
  routineStore: RoutineStore;
  scheduledTaskStore: ScheduledTaskStore;
}
