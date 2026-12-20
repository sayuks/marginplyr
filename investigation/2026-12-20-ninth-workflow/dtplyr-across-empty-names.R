# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr across() with an empty .names returns a column plain dplyr and
# native dtplyr refuse (#2119).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# On a dtplyr step, an across() with one function whose `.names` template
# expands to an empty name for a column is not refused: the output takes the
# source column's name. dplyr, native dtplyr, dbplyr and Arrow all refuse the
# same call with "Names can't be empty".
# The dtplyr branch of rewrite_across_selection() writes the expanded names into
# the selection as dplyr::all_of(c(<out> = "<src>")) and drops `.names`; an
# empty name in a named all_of() vector means "no rename" to tidyselect.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({
  library(dplyr)
  library(dtplyr)
})

df <- data.frame(
  g = c("a", "a", "b", "b", "b"),
  v = c(1, 2, 3, 4, 10),
  w = c(2, 1, 1, 3, 1)
)

show <- function(label, f) {
  cat("--", label, "\n")
  out <- tryCatch(f(), error = identity)
  if (inherits(out, "error")) {
    cat("   ERROR:", conditionMessage(out), "\n")
    cat("   class:", paste(class(out), collapse = ", "), "\n")
  } else {
    print(as.data.frame(out))
  }
}

cat("Expected: the call is refused, as dplyr and native dtplyr refuse it\n")
cat("(\"Names can't be empty\"), and no column named `v` is created.\n\n")

# Shape 1: `.names` evaluates to the empty string for a single column.
show("marginplyr, lazy_dt(), .names = \"\"", function() {
  summarise_with_margins(lazy_dt(df), across(v, mean, .names = ""),
                         .grouping = rollup(g)) |> collect()
})
show("native dtplyr summarise(.by = g), same across()", function() {
  lazy_dt(df) |> summarise(across(v, mean, .names = ""), .by = g) |> collect()
})
show("native dtplyr ungrouped summarise(), same across()", function() {
  lazy_dt(df) |> summarise(across(v, mean, .names = "")) |> collect()
})
show("marginplyr, local data frame", function() {
  summarise_with_margins(df, across(v, mean, .names = ""),
                         .grouping = rollup(g))
})

# What the package hands dtplyr: the selection renamed to "" and no `.names`.
cat("-- show_query() of the marginplyr dtplyr result (look for `v = mean(v)`)\n")
print(show_query(summarise_with_margins(
  lazy_dt(df), across(v, mean, .names = ""), .grouping = rollup(g)
)))

# Shape 2: a glue template that is empty for one column only.
tmpl <- "{ifelse(.col == 'v', '', paste0('m_', .col))}"
show("marginplyr, lazy_dt(), template empty for v", function() {
  summarise_with_margins(lazy_dt(df), across(c(v, w), mean, .names = tmpl),
                         .grouping = rollup(g)) |> collect()
})
show("native dtplyr summarise(.by = g), same across()", function() {
  lazy_dt(df) |> summarise(across(c(v, w), mean, .names = tmpl), .by = g) |>
    collect()
})

# Shape 3: a one-entry list takes the same branch.
show("marginplyr, lazy_dt(), list(m = mean), template empty for v", function() {
  summarise_with_margins(lazy_dt(df),
                         across(c(v, w), list(m = mean), .names = tmpl),
                         .grouping = rollup(g)) |> collect()
})
show("native dtplyr summarise(.by = g), same across()", function() {
  lazy_dt(df) |>
    summarise(across(c(v, w), list(m = mean), .names = tmpl), .by = g) |>
    collect()
})

# Planning still holds the empty name while the result holds `v`: a later
# share naming `v` is told `v` is an input column and offered the summary ``.
show("marginplyr, lazy_dt(), .names = \"\" then share_of_total(v)", function() {
  summarise_with_margins(lazy_dt(df), across(v, sum, .names = ""),
                         sh = share_of_total(v), .grouping = rollup(g)) |>
    collect()
})

# Control: with two functions the dtplyr branch keeps `.names`, and the call is
# refused as it is natively.
show("marginplyr, lazy_dt(), two functions, both names empty for v", function() {
  summarise_with_margins(
    lazy_dt(df),
    across(c(v, w), list(m = mean, s = sum),
           .names = "{ifelse(.col == 'v', '', paste0(.col, .fn))}"),
    .grouping = rollup(g)
  ) |> collect()
})
