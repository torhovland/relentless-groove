# Web API resource hook

`useApiResource` loads one authenticated, schema-validated GET and owns its
abort, loading, error, reload and header-spinner state. `useApiResources` loads
several requests as one resource so one failure leaves the data unset instead of
half updated. Put every input that should trigger a refetch in the path and pass
`null` while there is nothing to load; a request aborted by a path change or an
unmount never reaches state. Passing `pollIntervalMs` refetches in the
background on that interval while the page is visible and again when the tab
becomes visible, which is how a shared routine timer reaches another device.
