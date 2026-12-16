# dbplyr 2.6.1 renders and evaluates some calls differently from 2.6.0, so an
# assertion about either asks here which release it is held against.

# dbplyr 2.6.1 renders a PostgreSQL cast with the `::` operator (dbplyr #1875);
# 2.6.0 renders `CAST(expr AS type)`.
postgres_cast <- function(expr, type) {
  if (utils::packageVersion("dbplyr") >= "2.6.1") {
    sprintf("(%s)::%s", expr, type)
  } else {
    sprintf("CAST(%s AS %s)", expr, type)
  }
}

# dbplyr 2.6.1 evaluates a `c()` that is not under `remote()` as R while it
# captures a verb's expressions (dbplyr #1870), so a name there is a variable
# of the caller's environment. A `c()` it leaves, and every `c()` on 2.6.0,
# reaches translation, which reads a name in one on a `case_match()` arm's
# left side as a column and takes any other's as the caller's text.
dbplyr_evaluates_c <- function() {
  utils::packageVersion("dbplyr") >= "2.6.1"
}

# dbplyr 2.6.1 refuses an untranslated verb through `stop_unsupported_verb()`
# (dbplyr #1865), which words the refusal differently from 2.6.0.
unsupported_verb_fragment <- function() {
  if (utils::packageVersion("dbplyr") >= "2.6.1") {
    "isn't supported on this backend"
  } else {
    "is not supported on database backends"
  }
}
