# API query validation

Query strings arrive as strings. Each route declares a Zod schema and validates
it with `zValidator("query", schema)`; integer ids use `z.coerce.number()` and
dates use the shared `dateSchema`. A failure becomes the shared validation error
with the issues attached. A list-scanning route must not accept an unbounded
string as an id.
