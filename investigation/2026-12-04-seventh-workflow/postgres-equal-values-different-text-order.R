# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Values PostgreSQL groups as equal but casts to different text sort apart
# from their subtotal (#1922).
if (!all(nzchar(vapply(c("RPostgres", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1 (lane pgtypes2): on PostgreSQL, under a character .margin_label and
# .sort = "last" (or "first"), detail rows whose dimension values are equal to the
# database (numeric 10 = 10.0 = 10.00; interval '1 day' = '24 hours') but cast to
# different text are ordered apart from the subtotal that summarizes them.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
con <- DBI::dbConnect(RPostgres::Postgres())
sch <- "hunt_pgtypes2_cand1"
ex <- function(s) invisible(DBI::dbExecute(con, s))
tryCatch({
  ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE")); ex(paste0("CREATE SCHEMA ", sch)); ex(paste0("SET search_path = ", sch))
  ex("CREATE TABLE t (num numeric, itv interval, h text, v int)")
  ex("INSERT INTO t VALUES (10, '1 day', 'x', 1), (10.0, '24 hours', 'y', 2), (100, '2 days', 'y', 4), (10.00, '1 day', 'z', 8), (9.5, '1 hour', 'x', 16)")
  print(DBI::dbGetQuery(con, "SELECT 10::numeric = 10.0::numeric AS numeric_equal, '1 day'::interval = '24 hours'::interval AS interval_equal"))
  tb <- tbl(con, "t")
  for (d in c("num", "itv")) {
    cat("\n================ dimension", d, "\n-- native per-grain summaries (what each subtotal summarizes)\n")
    print(as.data.frame(tb |> group_by(.data[[d]], h) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> collect()))
    print(as.data.frame(tb |> group_by(.data[[d]]) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> collect()))
    for (dup in c("drop", "keep")) {
      r <- tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(!!rlang::sym(d), h), .id = "gid", .sort = "last", .duplicates = dup) |> collect()
      cat("\n-- marginplyr .sort = 'last', default label 'Total', .duplicates =", dup, "\n"); print(as.data.frame(r))
      sub_pos <- which(r$gid == 2L & r$s == 11)
      kids <- which(r$gid == 1L & r$s %in% c(1, 2, 8))
      cat("EXPECTED: subtotal s=11 placed directly after its three detail rows (s = 1, 2, 8)\n")
      cat("OBSERVED: subtotal at row", sub_pos, "; its detail rows at rows", paste(kids, collapse = ","), "; detail rows after the subtotal:", sum(kids > sub_pos),
          "; other rows inside the span:", paste(setdiff(seq(min(c(sub_pos, kids)), max(c(sub_pos, kids))), c(sub_pos, kids)), collapse = ","), "\n")
    }
    cat("\n-- control A: same call with .margin_label = NULL (dimension keeps its type): contiguous\n")
    print(as.data.frame(tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(!!rlang::sym(d), h), .id = "gid", .sort = "last", .margin_label = NULL) |> collect()))
    cat("\n-- control B: fully native composition, no marginplyr: per-grain group_by(), as.character(), union_all(), arrange() by the documented key\n")
    g1 <- tb |> group_by(.data[[d]], h) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> mutate(k = as.character(.data[[d]]), b1 = 0L, b2 = 0L) |> select(k, h, s, b1, b2)
    g2 <- tb |> group_by(.data[[d]]) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> mutate(k = as.character(.data[[d]]), h = "Total", b1 = 0L, b2 = 1L) |> select(k, h, s, b1, b2)
    g3 <- tb |> summarise(s = sum(v, na.rm = TRUE)) |> mutate(k = "Total", h = "Total", b1 = 1L, b2 = 1L) |> select(k, h, s, b1, b2)
    print(as.data.frame(union_all(union_all(g1, g2), g3) |> arrange(b1, as.integer(is.na(k)), k, b2, as.integer(is.na(h)), h) |> collect()))
  }
  cat("\n-- scope: .sort = 'first' and expand_with_margins()\n")
  print(as.data.frame(tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(num, h), .id = "gid", .sort = "first") |> collect()))
  print(as.data.frame(tb |> expand_with_margins(.grouping = rollup(itv), .id = "gid", .sort = "last") |> select(itv, gid, v) |> collect()))
}, error = function(e) print(e), finally = { ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE")); DBI::dbDisconnect(con) })
invisible(0)
