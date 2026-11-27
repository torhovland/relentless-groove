# Deploy workflow

`.github/workflows/deploy.yml` runs after CI succeeds on `main` and may also be
dispatched from `main` for a commit with a successful CI run. It always deploys
the verified `head_sha`. One job builds and pushes the API image; the production
job runs migrations against the unpooled Neon URL, deploys the API to Cloud Run,
captures the service URL, builds the web with that URL and publishes
`apps/web/dist` to Cloudflare Pages. A running deploy is never cancelled, so two
migrations cannot run at once. Production has no approval gate.
