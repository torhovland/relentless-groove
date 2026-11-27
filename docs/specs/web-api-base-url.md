# Web API base URL

`apps/web/src/apiUrl.ts` is the only module that reads `VITE_API_URL`. Every
caller passes an API path to `fetchJsonAuthed` or `requestParsed`, which resolve
it through `apiUrl`. The deploy build sets the value to the Cloud Run URL; local
development leaves it empty so the Vite proxy handles `/api`. The lint rule
refuses a new direct `VITE_API_URL` read. See ADR 0044.
