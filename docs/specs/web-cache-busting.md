# Web cache busting

`apps/web/public/_headers` sets `Cache-Control: no-cache` on the app shell, the
SPA fallback, `sw.js` and the manifest, so a new deploy is picked up on the next
visit. Vite's content-hashed files under `/assets/*` are immutable and cached for
a year. Cloudflare Pages serves the SPA fallback from `_redirects`.
