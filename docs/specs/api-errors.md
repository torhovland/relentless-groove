# API errors

Every failed response uses
`{ error: { code, message, details? } }` from `packages/shared/src/apiError.ts`.
Routes call the helpers in `apps/api/src/http/errors.ts` (`badRequest`,
`validationFailed`, `unauthorized`, `forbidden`, `notFound`,
`serviceUnavailable`) rather than building a body by hand. A validation failure
carries `details.issues` from Zod. A missing resource for this account is a 404,
never a 403 that leaks its existence.
