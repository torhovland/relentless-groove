import type { ReactNode } from "react";
import { AdminPage } from "./admin/AdminPage";
import { InboxPage } from "./inbox/InboxPage";
import type { Page } from "./navigation";
import { NextActionsPage } from "./next/NextActionsPage";
import { ProjectsPage } from "./projects/ProjectsPage";
import { ReviewPage } from "./review/ReviewPage";
import { RoutinesPage } from "./routines/RoutinesPage";
import { ScheduledTasksPage } from "./scheduledTasks/ScheduledTasksPage";
import { SettingsPage } from "./settings/SettingsPage";
import { TodayPage } from "./today/TodayPage";

type PageRenderer = () => ReactNode;

/**
 * The single map from a page to its component. A new page adds one entry here
 * and one definition in `navigation.tsx`, and the type system then requires
 * both to exist.
 */
const PAGE_RENDERERS: Record<Page, PageRenderer> = {
  today: () => <TodayPage />,
  inbox: () => <InboxPage />,
  next: () => <NextActionsPage />,
  projects: () => <ProjectsPage />,
  routines: () => <RoutinesPage />,
  scheduledTasks: () => <ScheduledTasksPage />,
  review: () => <ReviewPage />,
  settings: () => <SettingsPage />,
  admin: () => <AdminPage />,
};

/** Renders the top-level page selected by the URL. */
export function PageOutlet({ page }: { page: Page }): ReactNode {
  return PAGE_RENDERERS[page]();
}
