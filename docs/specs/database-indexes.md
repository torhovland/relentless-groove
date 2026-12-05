# Database indexes

Every user-owned table has an index that starts with `user_id`, because every
read is scoped to the signed-in account. Tasks add `(user_id, status)` and
`(user_id, due_date)`; projects add `(user_id, status)`; routine logs add
`(routine_id, date)` for period sums; scheduled task completions add
`(scheduled_task_id, date)`. A partial unique index on `(user_id)` where
`scheduled_tasks.built_in` is true keeps exactly one built-in review task per
account. Foreign keys to `users` cascade, so deleting an account removes its
data. Foreign keys to areas and projects set the column to null so a deleted
container does not delete the work inside it.
