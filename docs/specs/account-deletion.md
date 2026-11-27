# Account deletion

`DELETE /api/me` deletes the signed-in account. Every user-owned table
references `users.id` with `ON DELETE CASCADE`, so one statement removes the
tasks, projects, areas, routines and routine logs with it. The client signs out
after the request; the next request would provision a fresh empty account. The
Settings page confirms the action through `ConfirmDialog`.
