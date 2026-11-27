import type { ReactNode } from "react";
import { CurrentUserLoadError } from "./CurrentUserProvider";
import { PageOutlet } from "./PageOutlet";
import { SignInPage } from "./SignInPage";
import { cn } from "./components/cn";
import { pageWidthClass, type Page } from "./navigation";

interface AppBodyProps {
  signedIn: boolean;
  authLoading: boolean;
  userLoading: boolean;
  page: Page;
  onSignIn: () => void;
}

/** The content panel: the landing page or the page the URL shows. */
export function AppBody(props: AppBodyProps): ReactNode {
  const { signedIn, page } = props;
  const contentWidth = signedIn ? pageWidthClass(page) : "max-w-5xl";

  return (
    <div
      className={cn(
        "mx-auto flex w-full",
        contentWidth,
        "flex-col gap-4 px-0 py-4 sm:px-4 sm:py-6",
      )}
      data-testid="app-panel"
    >
      <CurrentUserLoadError />
      {renderBody(props)}
    </div>
  );
}

function renderBody({
  signedIn,
  authLoading,
  userLoading,
  page,
  onSignIn,
}: AppBodyProps): ReactNode {
  if (!signedIn) {
    return authLoading ? (
      <p className="text-base text-muted-foreground">Loading…</p>
    ) : (
      <SignInPage onSignIn={onSignIn} />
    );
  }
  if (userLoading) {
    return (
      <p className="text-base text-muted-foreground">Loading your account…</p>
    );
  }
  return <PageOutlet page={page} />;
}
