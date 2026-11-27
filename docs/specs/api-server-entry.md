# API server entry

`apps/api/src/index.ts` exports the side-effect-free `createApp(options)`.
`apps/api/src/server.ts` is the executable: it loads `.env` for local
development, builds the app and exports Bun's `{ port, hostname, fetch }`. Tests
import `createApp` and never touch a developer's environment. The API image runs
the bundled `server.js`.
