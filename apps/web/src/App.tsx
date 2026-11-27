import { useEffect } from "react";
import { AppBody } from "./AppBody";
import { AppHeader } from "./AppHeader";
import { AppStatusProvider, useAppStatus } from "./AppStatus";
import { hasAuthCallbackParams } from "./auth/callback";
import { useAuth } from "./auth";
import { CurrentUserProvider, useCurrentUser } from "./CurrentUserProvider";
import {
  DEFAULT_PAGE,
  navigateToPage,
  NavigationProvider,
  pageForPath,
  useLocationPath,
} from "./navigation";
import { PwaBanners } from "./PwaBanners";
import { usePwa } from "./PwaContext";

export function App() {
  return (
    <AppStatusProvider>
      <CurrentUserProvider>
        <AppShell />
      </CurrentUserProvider>
    </AppStatusProvider>
  );
}

function AppShell() {
  const auth = useAuth();
  const pwa = usePwa();
  const { status } = useAppStatus();
  const { user, loading: loadingUser } = useCurrentUser();
  const path = useLocationPath();
  const page = pageForPath(path) ?? DEFAULT_PAGE;
  const signedIn = auth.isAuthenticated;
  const isAdmin = user?.role === "admin";

  useEffect(() => {
    // The Auth0 SDK consumes its callback query after the first render. Leave
    // the URL alone until it has, or the redirect drops the code.
    if (auth.isLoading || loadingUser || hasAuthCallbackParams()) {
      return;
    }
    if (!signedIn) {
      return;
    }
    if (pageForPath(path) === null) {
      navigateToPage(DEFAULT_PAGE, { replace: true });
      return;
    }
    if (page === "admin" && user !== null && !isAdmin) {
      navigateToPage("today", { replace: true });
    }
  }, [auth.isLoading, loadingUser, signedIn, path, page, user, isAdmin]);

  return (
    <NavigationProvider navigate={navigateToPage}>
      <div className="flex min-h-screen w-full flex-col">
        <AppHeader
          signedIn={signedIn}
          loading={auth.isLoading}
          firstName={auth.firstName}
          picture={auth.picture}
          isAdmin={isAdmin}
          status={status}
          page={page}
          installable={pwa.installable}
          onInstall={() => void pwa.install()}
          onNavigate={navigateToPage}
          onSignOut={() => void auth.logout()}
        />
        <PwaBanners
          offline={pwa.offline}
          updateReady={pwa.updateReady}
          onReload={() => pwa.reloadForUpdate()}
        />
        <AppBody
          signedIn={signedIn}
          authLoading={auth.isLoading}
          userLoading={loadingUser}
          page={page}
          onSignIn={() => void auth.login()}
        />
      </div>
    </NavigationProvider>
  );
}
