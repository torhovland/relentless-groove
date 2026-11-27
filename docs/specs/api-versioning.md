# API versioning

`packages/shared/src/apiVersion.ts` defines `API_CONTRACT_VERSION`,
`API_MIN_SUPPORTED_VERSION` and the `x-relentless-groove-api-version` header.
Every web request carries the version. The API refuses a version outside the
supported range with `426` and `api_version_mismatch`; the web app then offers a
reload. Bump the contract when a request or response shape changes
incompatibly, and hold the minimum at the previous value for one release so the
two deploys can overlap.
