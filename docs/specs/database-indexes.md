# Database indexes

Every user-owned table has an index that starts with `user_id`, because every
read is scoped to the signed-in account. Tasks add `(user_id, status)` and
`(user_id, due_date)`; projects add `(user_id, status)`; routine logs add
`(routine_id, date)` for period sums. Foreign keys to `users` cascade, so
deleting an account removes its data. Foreign keys to areas and projects set the
column to null so a deleted container does not delete the work inside it.
