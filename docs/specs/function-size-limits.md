# Function size limits

ESLint bounds every production function at complexity 30, 200 lines and 5
positional parameters. The numbers are a ratchet: an oversized handler is split
when it is written rather than after review, and the limits tighten as the tree
shrinks. A new positional boolean becomes an options object. Tests are exempt.
See ADR 0061.
