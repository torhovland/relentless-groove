# Web routing

`apps/web/src/navigation.tsx` owns every page's path, menu label and content
width. `PageOutlet` maps each page to its component. Navigation uses the History
API and `useLocationPath` subscribes through `useSyncExternalStore`, so a reload
on a deep link lands on the same page and back/forward work. An unknown path
redirects to Today; a member who opens `/admin` is redirected to Today.
