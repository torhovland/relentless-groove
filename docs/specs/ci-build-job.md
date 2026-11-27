# CI build job

The `build` job in `.github/workflows/ci.yml` runs a real `bun run build` and
builds `apps/api/Dockerfile`. It proves the Vite bundle, the Bun bundle and the
Dockerfile's workspace manifests resolve before a deploy builds the same
artifacts. Nothing is pushed and no registry is logged in to; the Sentry build
arguments stay unset so the image skips the source-map upload.
