# Third-party notices

The web build runs `apps/web/notices/third-party-notices.ts` and writes
`dist/third-party-licenses.txt` with the licence text of every package Vite
bundles. Keeping the notices in the deployed output is part of the attribution
duty the source-available licence describes. A package whose licence cannot be
found fails the build rather than shipping without a notice.
