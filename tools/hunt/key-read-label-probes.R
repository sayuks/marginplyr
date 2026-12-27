# Probes for `regression-sweep.R`: the `summary` that the refusal of a held key
# read names, for a key whose name data.table locks beside the others (#2203).
# A probe returns the condition's `summary`, or the call's value. In `shapes`,
# `K` stands for the key as a string and `B` for it as a name.
suppressMessages(library(dplyr))
d <- data.frame(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
                u = 1:3)
keys <- c("g", ".x", ".", ".SD", ".BY", ".N", ".I", ".GRP", ".NGRP", ".SDall",
          ".xSD", ".iSD", ".EACHI", ".data", "..g", "T")
shapes <- list(
  lambda = quote(across(v, ~ paste0(.data[[K]], "!"))),
  bare = quote(across(v, ~ paste0(B, "!"))),
  qualified = quote(dplyr::across(v, ~ paste0(.data[[K]], "!"))),
  two = quote(across(c(v, u), ~ paste0(.data[[K]], "!"))),
  where = quote(across(where(is.numeric), ~ paste0(.data[[K]], "!"))),
  list = quote(across(v, list(a = ~ paste0(.data[[K]], "!")))),
  literal = quote(across(v, list(function(x) paste0(.data[[K]], "!")))),
  names = quote(across(v, ~ paste0(.data[[K]], "!"), .names = "{.col}_z")),
  forwarded = quote(across(v, paste0, .data[[K]])),
  evaluated = quote(across(v, identity(paste0), .data[[K]])),
  plain = quote(paste0(.data[[K]], "!")),
  nested = quote(paste0(unlist(across(v, max)), .data[[K]])),
  reduced = quote(across(v, ~ paste0(max(.data[[K]]), max(.x)))),
  reduced_forwarded = quote(across(v, paste0, max(.data[[K]]))),
  reduced_plain = quote(paste0(max(.data[[K]]), "!"))
)
inputs <- list(
  dtplyr = function(x) dtplyr::lazy_dt(x),
  arrow = function(x) arrow::arrow_table(x),
  local = identity
)
outcome <- function(call) {
  tryCatch({
    x <- as.data.frame(collect(call()))
    x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
    rownames(x) <- NULL
    x
  }, marginplyr_key_read_cardinality_error = function(cnd) {
    list(summary = cnd$summary, message = conditionMessage(cnd))
  })
}
probes <- list()
for (input in names(inputs)) for (key in keys) for (shape in names(shapes)) {
  for (output in c("", "w")) for (grouping in c("by", "rollup", "share")) {
    local({
      frame <- d
      names(frame)[[1L]] <- key
      expr <- do.call(substitute, list(
        shapes[[shape]], list(K = key, B = as.name(key))
      ))
      dots <- stats::setNames(
        list(rlang::new_quosure(expr, globalenv())), output
      )
      set <- if (grouping == "by") {
        rlang::exprs(.by = dplyr::all_of(!!key))
      } else {
        rlang::exprs(.grouping = marginplyr::rollup(dplyr::all_of(!!key), h))
      }
      if (grouping == "share") {
        dots <- c(dots, rlang::quos(
          s = sum(u), p = marginplyr::share_of_total(s)
        ))
      }
      input <- input
      at <- paste(input, grouping, shape, key, output, sep = ":")
      if (input != "local" || grouping != "share") {
        probes[[at]] <<- function() {
          outcome(function() {
            rlang::inject(marginplyr::summarize_with_margins(
              inputs[[input]](frame), !!!dots, !!!set
            ))
          })
        }
      }
    })
  }
}
