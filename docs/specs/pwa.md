# PWA

The web app is installable and keeps its app shell available offline. The Vite
build runs `apps/web/pwa/buildServiceWorker.ts`, which hashes the finished
output, stamps the build id into `index.html` and writes `dist/sw.js` with the
precache list. The worker is registered only in a production build. It serves
navigation network-first with the cached shell as a fallback, serves precached
assets cache-first, and never reads or caches `/api/*`. A waiting update is
offered as a reload banner; a build the API refuses triggers the same banner.
See ADR 0018.
