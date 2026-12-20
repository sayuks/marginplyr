# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a key read whose first extent is 1, such as t(g), passes the
# #1969 check and returns one row per input row (#2118).
if (!all(nzchar(vapply(c("dtplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Lane r2dtkey, candidate 1.
#
# On a dtplyr step, a summary that reads a key its grouping set holds is
# checked for one value per group with `NROW(value) != 1L`
# (check_dtplyr_key_read()). A one-row matrix whose width is the group's size,
# such as `t(g)`, `rbind(g)` or `matrix(paste0(g, "!"), nrow = 1)`, passes that
# check, and data.table then spreads the matrix over one row per element, so the
# result has one row per input row of each multi-row group, with the other
# summaries repeated. No condition is raised.
#
# Native control on the same backend: dtplyr's own summarise() of the same
# call, `.by = g`, which returns one row per group. The caller wrote neither the
# key copy nor the regrouping that makes `g` group-length in marginplyr's branch.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))

d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4))

outcome <- function(expr) {
  tryCatch(
    {
      r <- as.data.frame(collect(expr))
      sprintf("%d rows; g = %s; s = %s; sum(s) = %s", nrow(r),
              paste(r$g, collapse = ","), paste(r$s, collapse = ","), sum(r$s))
    },
    error = function(e) paste0("error <", class(e)[[1L]], ">: ",
                               conditionMessage(e))
  )
}

cat("Expected (#1969, ADR 0044 amendment): one row per group per grouping set,",
    "or marginplyr_key_read_cardinality_error. Never extra rows.\n\n")

reads <- rlang::exprs(
  `t(g)` = t(g),
  `rbind(g)` = rbind(g),
  `matrix(paste0(g, "!"), nrow = 1)` = matrix(paste0(g, "!"), nrow = 1)
)
for (label in names(reads)) {
  read <- reads[[label]]
  cat("== x =", label, "\n")
  cat("native dtplyr summarise(.by = g):          ",
      outcome(summarise(dtplyr::lazy_dt(d), s = sum(v), x = !!read, .by = g)),
      "\n")
  cat("summarize_with_margins(.by = g):           ",
      outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                     x = !!read, .by = g)), "\n")
  cat("summarize_with_margins(.by = g, rollup(h)):",
      outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                     x = !!read, .by = g,
                                     .grouping = rollup(h))), "\n")
  # The composition marginplyr builds, written natively: copy the key, group
  # by the copy, rename back. The caller writes none of these steps.
  cat("native composition (copy key, .by copy):   ",
      outcome(dtplyr::lazy_dt(d) |> mutate(k = g) |>
                summarise(s = sum(v), x = !!read, .by = k) |>
                rename(g = k)), "\n")
  cat("for reference, the same read the check sees as a vector, paste0(g, \"!\"):",
      outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                     x = paste0(g, "!"), .by = g)), "\n\n")
}

# data.table spreads any 1 x n matrix in j, natively too; the difference here is
# that the width is the group's size only because the key copy makes `g`
# group-length in the branch.
cat("== no-key twin x = t(v), where native dtplyr spreads the matrix as well\n")
cat("native dtplyr:           ",
    outcome(summarise(dtplyr::lazy_dt(d), s = sum(v), x = t(v), .by = g)), "\n")
cat("summarize_with_margins:  ",
    outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v), x = t(v),
                                   .by = g)), "\n\n")

cat("== the same matrix inside a top-level across() ~ lambda\n")
cat("native dtplyr:           ",
    outcome(summarise(dtplyr::lazy_dt(d), s = sum(v),
                      across(v, ~ t(paste0(g, max(.x))), .names = "x"), .by = g)),
    "\n")
cat("summarize_with_margins:  ",
    outcome(summarize_with_margins(dtplyr::lazy_dt(d), s = sum(v),
                                   across(v, ~ t(paste0(g, max(.x))), .names = "x"),
                                   .by = g)), "\n\n")

cat("== the local data frame, which keeps one row per group",
    "(vctrs sizes a matrix by its rows)\n")
local <- summarize_with_margins(d, s = sum(v), x = t(g), .by = g)
cat(nrow(local), "rows; class(x) =", class(local$x)[[1L]], "\n")

cat("\n== beside a share the share path takes the read instead and refuses it\n")
cat("summarize_with_margins:  ",
    tryCatch({
      r <- as.data.frame(collect(summarize_with_margins(
        dtplyr::lazy_dt(d), s = sum(v), p = share_of_total(s), x = t(g),
        .by = g
      )))
      sprintf("%d rows; g = %s; p = %s", nrow(r), paste(r$g, collapse = ","),
              paste(format(r$p, digits = 3), collapse = ","))
    }, error = function(e) paste0("error <", class(e)[[1L]], ">: ",
                                  conditionMessage(e))), "\n")
