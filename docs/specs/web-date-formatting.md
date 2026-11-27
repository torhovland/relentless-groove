# Web date formatting

Stored `YYYY-MM-DD` keys are parsed and formatted in UTC by
`apps/web/src/dateFormat.ts`, so a device west of Greenwich cannot shift a day.
The module owns the cached `Intl.DateTimeFormat` instances for short and long
month, weekday and year labels. API responses carry dates as `YYYY-MM-DD` and
timestamps as ISO instants; use the helpers rather than a new formatter.
