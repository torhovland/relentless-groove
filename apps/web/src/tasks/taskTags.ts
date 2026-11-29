import type { Task } from "@relentless-groove/shared";

/**
 * The tags to show for a task. An older row stores only the single `context`
 * field, so fall back to it until the row is written again.
 */
export function taskTags(task: Pick<Task, "context" | "contexts">): string[] {
  if (task.contexts.length > 0) {
    return task.contexts;
  }
  return task.context === null ? [] : [task.context];
}
