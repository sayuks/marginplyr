frame_inner_data <- function() {
  data.frame(
    g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"),
    v = 1:6, w = c(2, 1, 4, 3, 6, 7)
  )
}

frame_inner_inputs <- function() {
  data <- frame_inner_data()
  inputs <- list(
    data.frame = data,
    tibble = tibble::as_tibble(data),
    grouped = dplyr::group_by(data, .data$g)
  )
  if (suggest_available("data.table")) {
    inputs$data.table <- data.table::as.data.table(data)
  }
  inputs
}

# Names of the margin result against dplyr's at the grain the margin result
# holds `.by` and the one grouping set.
frame_inner_names <- function(data, summary, name = "") {
  summary <- rlang::set_names(list(rlang::enexpr(summary)), name)
  by <- if (dplyr::is_grouped_df(data)) {
    list()
  } else {
    list(.by = "g")
  }
  margins <- rlang::inject(summarize_with_margins(
    data, !!!summary, !!!by, .grouping = grouping_set("h")
  ))
  native <- rlang::inject(dplyr::summarise(
    dplyr::ungroup(data), !!!summary, .by = c("g", "h")
  ))
  # A named summary is packed into one column, so the names that differ are
  # the packed frame's own.
  inner <- function(result) if (nzchar(name)) names(result[[name]])
  list(
    margins = c(names(margins), inner(margins)),
    native = c(names(native), inner(native)),
    result = margins,
    native_result = native
  )
}

test_that("a rewritten unnamed tibble() argument is named as dplyr names it", {
  for (data in frame_inner_inputs()) {
    for (summary in list(
      quote(tibble::tibble(sum(dplyr::c_across(c(v, w))))),
      quote(tibble::tibble(any(dplyr::if_any(c(v, w), ~ .x > 3)))),
      quote(tibble::tibble(any(dplyr::if_all(c(v, w), ~ .x > 3)))),
      quote(tibble::tibble(ncol(dplyr::across(v, sum)))),
      quote(tibble::tibble(sum(dplyr::c_across(v)), sum(dplyr::c_across(w)))),
      quote(dplyr::tibble(sum(dplyr::c_across(c(v, w)))))
    )) {
      for (name in c("", "out")) {
        names <- rlang::inject(frame_inner_names(data, !!summary, name))
        expect_identical(names$margins, names$native)
      }
    }
  }
})

test_that("a rewritten unnamed data.frame() argument is named as dplyr does", {
  for (data in frame_inner_inputs()) {
    names <- frame_inner_names(
      data, data.frame(sum(dplyr::c_across(c(v, w))))
    )
    expect_identical(names$margins, names$native)
    names <- frame_inner_names(
      data, data.frame(sum(dplyr::c_across(c(v, w))), check.names = FALSE)
    )
    expect_identical(names$margins, names$native)
    names <- frame_inner_names(
      data, data.frame(sum(dplyr::c_across(v)) + sum(dplyr::c_across(w)) *
                         1000 + max(w) - min(w))
    )
    expect_identical(names$margins, names$native)
    names <- frame_inner_names(
      data, data.frame(sum(dplyr::c_across(v)), mean(w) + median(w) + max(w) -
                         min(w) + sd(w) * 1000 + var(w) + sum(w) * 2 +
                         prod(w) - length(w))
    )
    expect_identical(names$margins, names$native)
  }
})

test_that("two rewritten arguments stay apart and a later summary reads one", {
  result <- summarize_with_margins(
    frame_inner_data(),
    tibble::tibble(sum(dplyr::c_across(v)), sum(dplyr::c_across(w))),
    twice = `sum(dplyr::c_across(v))` * 2,
    .by = g, .grouping = grouping_set(h)
  )
  expect_identical(
    names(result),
    c("g", "h", "sum(dplyr::c_across(v))", "sum(dplyr::c_across(w))", "twice")
  )
  expect_identical(result$twice, 2 * result[["sum(dplyr::c_across(v))"]])
})

test_that("a Grouping helper argument is named after the caller's spelling", {
  result <- summarize_with_margins(
    frame_inner_data(), tibble::tibble(grouping_bit(h)),
    .grouping = rollup(h)
  )
  expect_identical(names(result), c("h", "grouping_bit(h)"))
  expect_identical(result[["grouping_bit(h)"]], c(0L, 0L, 1L))
  result <- summarize_with_margins(
    frame_inner_data(), tibble::tibble(s = sum(v), grouping_id(h)),
    .grouping = rollup(h)
  )
  expect_identical(names(result), c("h", "s", "grouping_id(h)"))
  expect_identical(result[["grouping_id(h)"]], c(0L, 0L, 1L))
})

test_that("an injected argument is named as dplyr names it", {
  embraced <- list(
    function(verb, data, x, ...) verb(data, tibble::tibble({{ x }}), ...),
    function(verb, data, x, ...) verb(data, data.frame({{ x }}), ...),
    function(verb, data, x, ...) {
      q <- rlang::enquo(x)
      verb(data, tibble::tibble(!!q), ...)
    },
    function(verb, data, x, ...) {
      q <- rlang::enquo(x)
      verb(data, data.frame(!!q), ...)
    }
  )
  for (data in frame_inner_inputs()) {
    by <- if (dplyr::is_grouped_df(data)) list() else list(.by = "g")
    for (x in list(
      quote(sum(dplyr::c_across(c(v, w)))),
      quote(any(dplyr::if_any(c(v, w), ~ .x > 3)))
    )) {
      for (wrap in embraced) {
        margins <- rlang::inject(wrap(
          summarize_with_margins, data, !!x, !!!by,
          .grouping = grouping_set("h")
        ))
        native <- rlang::inject(wrap(
          dplyr::summarise, dplyr::ungroup(data), !!x, .by = c("g", "h")
        ))
        expect_identical(names(margins), names(native))
      }
    }
  }
})

test_that("two injected arguments stay apart and a later summary reads one", {
  x1 <- rlang::quo(sum(dplyr::c_across(v)))
  x2 <- rlang::quo(sum(dplyr::c_across(w)))
  result <- summarize_with_margins(
    frame_inner_data(), tibble::tibble(!!x1, !!x2),
    twice = `sum(dplyr::c_across(v))` * 2,
    .by = g, .grouping = grouping_set(h)
  )
  expect_identical(
    names(result),
    c("g", "h", "sum(dplyr::c_across(v))", "sum(dplyr::c_across(w))", "twice")
  )
  expect_identical(result$twice, 2 * result[["sum(dplyr::c_across(v))"]])
})

test_that("an injected Grouping helper is named after the caller's spelling", {
  q <- rlang::quo(grouping_bit(h))
  embraced <- function(data, x, ...) {
    summarize_with_margins(data, tibble::tibble({{ x }}), ...)
  }
  for (result in list(
    summarize_with_margins(
      frame_inner_data(), tibble::tibble(!!q), .grouping = rollup(h)
    ),
    embraced(frame_inner_data(), grouping_bit(h), .grouping = rollup(h))
  )) {
    expect_identical(names(result), c("h", "grouping_bit(h)"))
    expect_identical(result[["grouping_bit(h)"]], c(0L, 0L, 1L))
  }
  # data.frame() deparses the quosure it receives, `~` included, and
  # `check.names` turns that into this name.
  embraced <- function(data, x, ...) {
    summarize_with_margins(data, data.frame({{ x }}), ...)
  }
  for (result in list(
    summarize_with_margins(
      frame_inner_data(), data.frame(!!q), .grouping = rollup(h)
    ),
    embraced(frame_inner_data(), grouping_bit(h), .grouping = rollup(h))
  )) {
    expect_identical(names(result), c("h", "X.grouping_bit.h."))
    expect_identical(result[["X.grouping_bit.h."]], c(0L, 0L, 1L))
  }
})

test_that("pick() and a frame-valued argument keep their names", {
  frame <- function(columns) {
    data.frame(lo = min(columns[[1L]]), hi = max(columns[[1L]]))
  }
  run <- function(summary) {
    rlang::inject(summarize_with_margins(
      frame_inner_data(), !!summary, .by = g, .grouping = grouping_set(h)
    ))
  }
  native <- dplyr::summarise(
    frame_inner_data(), tibble::tibble(nrow(dplyr::pick(v, w))), .by = c(g, h)
  )
  expect_identical(
    names(run(quote(tibble::tibble(nrow(dplyr::pick(v, w)))))),
    names(native)
  )
  expect_identical(
    names(run(quote(tibble::tibble(frame(dplyr::pick(v)))))),
    c("g", "h", "lo", "hi")
  )
  expect_identical(
    names(run(quote(tibble::tibble(frame(dplyr::c_across(v)))))),
    c("g", "h", "lo", "hi")
  )
})

test_that("a named argument reads the values of an unnamed rewritten one", {
  result <- summarize_with_margins(
    frame_inner_data(),
    tibble::tibble(sum(dplyr::c_across(c(v, w)))),
    twice = `sum(dplyr::c_across(c(v, w)))` * 2,
    .by = g, .grouping = grouping_set(h)
  )
  expect_identical(result[["sum(dplyr::c_across(c(v, w)))"]], c(6, 7, 18, 13))
  expect_identical(result$twice, c(12, 14, 36, 26))
})

test_that("a condition the wrapped argument raises is dplyr's own", {
  summary <- quote(tibble::tibble(sum(dplyr::c_across(nope))))
  margins <- rlang::catch_cnd(rlang::inject(summarize_with_margins(
    frame_inner_data(), !!summary, .by = g, .grouping = grouping_set(h)
  )), "error")
  native <- rlang::catch_cnd(rlang::inject(dplyr::summarise(
    frame_inner_data(), !!summary, .by = c(g, h)
  )), "error")
  expect_identical(
    conditionMessage(margins$parent), conditionMessage(native$parent)
  )
})

test_that("a matrix-valued argument is named as dplyr names it", {
  for (data in frame_inner_inputs()) {
    for (summary in list(
      quote(tibble::tibble(cbind(sum(dplyr::c_across(v)), 1))),
      quote(tibble::tibble(cbind(sum(dplyr::c_across(v))))),
      quote(tibble::tibble(array(sum(dplyr::c_across(v)), c(1, 1, 1)))),
      quote(data.frame(cbind(sum(dplyr::c_across(v))))),
      quote(data.frame(cbind(sum(dplyr::c_across(v)), 1)))
    )) {
      names <- rlang::inject(frame_inner_names(data, !!summary))
      expect_identical(names$margins, names$native)
      expect_false(any(grepl("..marginplyr_", names$margins, fixed = TRUE)))
    }
  }
})

test_that("a data.frame() argument is read with data.frame()'s own options", {
  classes <- function(result, name) {
    lapply(if (nzchar(name)) result[[name]] else result, class)
  }
  for (data in frame_inner_inputs()) {
    for (summary in list(
      quote(data.frame(
        paste(sum(dplyr::c_across(v))), stringsAsFactors = TRUE
      )),
      quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = FALSE)),
      quote(data.frame(array(sum(dplyr::c_across(v)), c(1, 1, 1)))),
      quote(data.frame(as.POSIXlt(
        sum(dplyr::c_across(v)), origin = "1970-01-01", tz = "UTC"
      ))),
      quote(data.frame(I(list(sum(dplyr::c_across(v))))))
    )) {
      for (name in c("", "out")) {
        # Unnamed, it fails natively.
        if (!nzchar(name) && !is.null(summary$fix.empty.names)) next
        names <- rlang::inject(frame_inner_names(data, !!summary, name))
        expect_identical(names$margins, names$native)
        expect_identical(
          classes(names$result, name), classes(names$native_result, name)
        )
      }
    }
  }
})

test_that("an unnamed summary whose column keeps an empty name fails", {
  summary <- quote(
    data.frame(sum(dplyr::c_across(v)), fix.empty.names = FALSE)
  )
  caught <- function(code) tryCatch(code, error = function(cnd) cnd)
  native <- caught(rlang::inject(dplyr::summarise(
    frame_inner_data(), !!summary, .by = c(g, h)
  )))
  margins <- caught(rlang::inject(summarize_with_margins(
    frame_inner_data(), !!summary, .by = g, .grouping = grouping_set(h)
  )))
  expect_s3_class(native, "error")
  expect_s3_class(margins, "error")
  expect_identical(conditionMessage(margins), conditionMessage(native))
})

test_that("a non-literal fix.empty.names is read as data.frame() reads it", {
  for (data in frame_inner_inputs()) {
    for (summary in list(
      rlang::call2(
        quote(data.frame), quote(sum(dplyr::c_across(v))),
        fix.empty.names = as.name("T")
      ),
      quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = !FALSE)),
      quote(data.frame(
        sum(dplyr::c_across(v)), sum(dplyr::c_across(w)), fix.empty.names = 1
      )),
      quote(data.frame(
        sum(dplyr::c_across(v)), fix.empty.names = identity(FALSE)
      ))
    )) {
      kept_empty <- identical(summary$fix.empty.names, quote(identity(FALSE)))
      for (name in c("", "out")) {
        # Unnamed, an empty name fails natively.
        if (!nzchar(name) && kept_empty) {
          next
        }
        names <- rlang::inject(frame_inner_names(data, !!summary, name))
        expect_identical(names$margins, names$native)
      }
    }
  }
})

test_that("a non-literal fix.empty.names is evaluated as often as dplyr does", {
  evaluations <- 0L
  fix <- function(value) {
    evaluations <<- evaluations + 1L
    value
  }
  count <- function(run) {
    evaluations <<- 0L
    run
    evaluations
  }
  for (data in frame_inner_inputs()) {
    for (summary in list(
      quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = fix(TRUE))),
      quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = fix(FALSE))),
      quote(data.frame(
        sum(dplyr::c_across(v)), sum(dplyr::c_across(w)),
        fix.empty.names = fix(TRUE)
      ))
    )) {
      by <- if (dplyr::is_grouped_df(data)) list() else list(.by = "g")
      margins <- count(rlang::inject(summarize_with_margins(
        data, out = !!summary, !!!by, .grouping = grouping_set("h")
      )))
      native <- count(rlang::inject(dplyr::summarise(
        dplyr::ungroup(data), out = !!summary, .by = c("g", "h")
      )))
      expect_identical(margins, native)
    }
  }
})

test_that("a value of a class outside base is named as dplyr names it", {
  for (summary in list(
    quote(data.frame(
      structure(sum(dplyr::c_across(v)), class = c("other", "Date"))
    )),
    quote(data.frame(vctrs::new_vctr(sum(dplyr::c_across(v))))),
    # stats' `as.data.frame()` method gives two named columns.
    quote(data.frame(ftable(table(sum(dplyr::c_across(v))))))
  )) {
    for (name in c("", "out")) {
      names <- rlang::inject(
        frame_inner_names(frame_inner_data(), !!summary, name)
      )
      expect_identical(names$margins, names$native)
    }
  }
})

test_that("arguments sharing a spelling are each evaluated and named", {
  evaluations <- 0L
  count <- function(value) {
    evaluations <<- evaluations + 1L
    evaluations
  }
  summary <- quote(data.frame(
    count(sum(dplyr::c_across(v))), count(sum(dplyr::c_across(v))),
    count(sum(dplyr::c_across(v)))
  ))
  margins <- rlang::inject(summarize_with_margins(
    frame_inner_data(), out = !!summary, .by = g, .grouping = grouping_set(h)
  ))
  native <- rlang::inject(dplyr::summarise(
    frame_inner_data(), out = !!summary, .by = c(g, h)
  ))
  expect_identical(names(margins$out), names(native$out))
  expect_identical(margins$out[[2L]] - margins$out[[1L]], rep(1L, 4L))
  expect_identical(margins$out[[3L]] - margins$out[[2L]], rep(1L, 4L))
})

test_that("a frame-valued argument beside a rewritten one keeps its names", {
  summary <- rlang::call2(
    quote(data.frame), quote(data.frame(a = 1)), quote(sum(dplyr::c_across(v))),
    fix.empty.names = as.name("T")
  )
  for (name in c("", "out")) {
    names <- rlang::inject(
      frame_inner_names(frame_inner_data(), !!summary, name)
    )
    expect_identical(names$margins, names$native)
  }
})

test_that("an argument and fix.empty.names are evaluated in dplyr's order", {
  order <- character()
  note <- function(label, value) {
    order <<- c(order, label)
    value
  }
  run <- function(verb) {
    order <<- character()
    verb
    order
  }
  summary <- quote(data.frame(
    note("argument", sum(dplyr::c_across(v))), note("later", 1),
    fix.empty.names = note("option", TRUE)
  ))
  expect_identical(
    run(rlang::inject(summarize_with_margins(
      frame_inner_data(), out = !!summary, .by = g,
      .grouping = grouping_set(h)
    )))[1:3],
    run(rlang::inject(dplyr::summarise(
      frame_inner_data(), out = !!summary, .by = c(g, h)
    )))[1:3]
  )
})

test_that("a condition raised in a data.frame() argument is dplyr's", {
  caught <- function(code, class) rlang::catch_cnd(code, class)
  for (summary in list(
    quote(data.frame(sum(dplyr::c_across(v)) + stop("boom"))),
    rlang::call2(
      quote(data.frame), quote(sum(dplyr::c_across(v)) + stop("boom")),
      fix.empty.names = as.name("T")
    ),
    quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = stop("boom"))),
    # Both stop, and dplyr evaluates the later argument first.
    quote(data.frame(
      sum(dplyr::c_across(v)), stop("argument"),
      fix.empty.names = stop("option")
    ))
  )) {
    margins <- caught(rlang::inject(summarize_with_margins(
      frame_inner_data(), out = !!summary, .by = g,
      .grouping = grouping_set(h)
    )), "error")
    native <- caught(rlang::inject(dplyr::summarise(
      frame_inner_data(), out = !!summary, .by = c(g, h)
    )), "error")
    expect_identical(conditionMessage(margins), conditionMessage(native))
    expect_identical(rlang::cnd_message(margins), rlang::cnd_message(native))
  }
  # dplyr names its own verb in the warning's first line, so the cause is what
  # is compared.
  cause <- function(cnd) {
    sub("^.*?\nCaused by", "Caused by", rlang::cnd_message(cnd))
  }
  summary <- quote(data.frame(sum(dplyr::c_across(v)) + {
    warning("boom")
    0
  }))
  margins <- caught(rlang::inject(summarize_with_margins(
    frame_inner_data(), out = !!summary, .by = g, .grouping = grouping_set(h)
  )), "warning")
  native <- caught(rlang::inject(dplyr::summarise(
    frame_inner_data(), out = !!summary, .by = c(g, h)
  )), "warning")
  expect_identical(cause(margins), cause(native))
})

test_that("an argument whose spelling cannot be a symbol keeps its value", {
  long <- strrep("x", 10001L)
  for (summary in list(
    # The label is the first line of the spelling, where the string sits.
    rlang::call2(quote(data.frame), rlang::call2(
      quote(nchar),
      rlang::call2(quote(paste0), long, quote(sum(dplyr::c_across(v))))
    )),
    rlang::call2(
      quote(data.frame), quote(sum(dplyr::c_across(v))),
      rlang::call2(quote(nchar), long)
    ),
    # `get()` reads the column the label's symbol would hide.
    rlang::call2(
      quote(data.frame), quote(sum(dplyr::c_across(v))),
      rlang::call2(
        quote(`+`), quote(sum(get("sum(dplyr::c_across(v))"))),
        rlang::call2(quote(nchar), long)
      )
    )
  )) {
    spellings <- vapply(as.list(summary)[-1L], function(arg) {
      nchar(deparse(arg, nlines = 1L)[[1L]], "bytes")
    }, integer(1))
    expect_gt(max(spellings), 10000L)
    data <- frame_inner_data()
    data[["sum(dplyr::c_across(v))"]] <- -data$v
    margins <- dplyr::arrange(rlang::inject(summarize_with_margins(
      data, out = !!summary, .by = g, .grouping = grouping_set(h)
    )), g, h)
    native <- dplyr::arrange(rlang::inject(dplyr::summarise(
      data, out = !!summary, .by = c(g, h)
    )), g, h)
    expect_identical(unname(as.list(margins$out)), unname(as.list(native$out)))
  }
})

# The margin result and dplyr's for `summary`, unnamed when `name` is empty,
# over `data` holding a column named after the label of `sum(c_across(v))`,
# or the error each raised.
long_frame_results <- function(data, summary, name = "") {
  data[["sum(dplyr::c_across(v))"]] <- -data[["v"]]
  summary <- rlang::set_names(list(summary), name)
  by <- if (dplyr::is_grouped_df(data)) list() else list(.by = "g")
  margins <- caught(rlang::inject(summarize_with_margins(
    data, !!!summary, !!!by, .grouping = grouping_set("h")
  )))
  native <- caught(rlang::inject(dplyr::summarise(
    dplyr::ungroup(data), !!!summary, .by = c("g", "h")
  )))
  arrange <- function(result) {
    if (inherits(result, "error")) {
      return(result)
    }
    as.list(dplyr::arrange(dplyr::ungroup(result), .data$g, .data$h))
  }
  list(margins = arrange(margins), native = arrange(native))
}

test_that("an argument whose spelling cannot be a symbol is named natively", {
  long <- strrep("x", 10001L)
  long_arg <- rlang::call2(quote(nchar), long)
  rewritten <- quote(sum(dplyr::c_across(v)))
  frame <- function(...) rlang::call2(quote(data.frame), ...)
  shapes <- list(
    frame(rewritten, long_arg),
    frame(long_arg, rewritten),
    frame(rewritten, rlang::call2(
      quote(`+`), quote(sum(get("sum(dplyr::c_across(v))"))), long_arg
    )),
    frame(rewritten, rlang::call2(
      quote(`+`),
      quote(nrow(dplyr::pick(dplyr::all_of("sum(dplyr::c_across(v))")))),
      long_arg
    )),
    frame(rewritten, rlang::call2(quote(I), long_arg)),
    frame(rewritten, long_arg, long_arg),
    frame(rewritten, long_arg, long_arg, check.names = FALSE),
    frame(rewritten, rewritten, long_arg, check.names = FALSE),
    frame(rewritten, long_arg, fix.empty.names = FALSE),
    frame(rewritten, n = long_arg),
    frame(rewritten, frame(a = long_arg))
  )
  for (data in frame_inner_inputs()) {
    for (summary in shapes) {
      results <- long_frame_results(data, summary, "out")
      expect_identical(names(results$margins$out), names(results$native$out))
      expect_identical(
        unname(as.list(results$margins$out)),
        unname(as.list(results$native$out))
      )
    }
  }
  # Unnamed, the nested frame's column is named by the inner call.
  results <- long_frame_results(
    frame_inner_data(), frame(rewritten, frame(a = long_arg))
  )
  expect_identical(results$margins, results$native)
})

test_that("an over-long argument's placeholder skips a symbol the call holds", {
  placeholder <- "..marginplyr frame argument 3"
  assign(placeholder, 7)
  summary <- rlang::call2(
    quote(data.frame), quote(sum(dplyr::c_across(v))), as.name(placeholder),
    rlang::call2(quote(nchar), strrep("x", 10001L))
  )
  for (data in frame_inner_inputs()) {
    by <- if (dplyr::is_grouped_df(data)) list() else list(.by = quote(g))
    margins <- dplyr::arrange(dplyr::ungroup(rlang::inject(
      summarize_with_margins(
        data, out = !!summary, !!!by, .grouping = grouping_set(h)
      )
    )), g, h)
    native <- dplyr::arrange(rlang::inject(dplyr::summarise(
      dplyr::ungroup(data), out = !!summary, .by = c(g, h)
    )), g, h)
    expect_identical(names(margins$out), names(native$out))
    expect_identical(unname(as.list(margins$out)), unname(as.list(native$out)))
  }
})

test_that("an over-long label is the column name dplyr would give", {
  long <- strrep("x", 10001L)
  label <- rlang::call2(quote(nchar), rlang::call2(
    quote(paste0), quote(sum(dplyr::c_across(v))), long
  ))
  shapes <- list(
    rlang::call2(quote(data.frame), label),
    rlang::call2(quote(data.frame), label, quote(sum(dplyr::c_across(w))))
  )
  for (summary in shapes) {
    results <- long_frame_results(frame_inner_data(), summary, "out")
    expect_identical(names(results$margins$out), names(results$native$out))
    expect_identical(
      unname(as.list(results$margins$out)), unname(as.list(results$native$out))
    )
    # Unnamed, dplyr refuses the column name as a symbol.
    results <- long_frame_results(frame_inner_data(), summary)
    expect_s3_class(results$native, "error")
    expect_s3_class(results$margins, "error")
    cause <- function(cnd) conditionMessage(cnd$parent %||% cnd)
    expect_match(cause(results$native), "limited to 10000 bytes")
    expect_identical(cause(results$margins), cause(results$native))
  }
})

test_that("a condition raised outside the wrapped argument's call is dplyr's", {
  summary <- quote(tibble::tibble(sum(dplyr::c_across(v)) + stop("boom")))
  margins <- rlang::catch_cnd(rlang::inject(summarize_with_margins(
    frame_inner_data(), !!summary, .by = g, .grouping = grouping_set(h)
  )), "error")
  native <- rlang::catch_cnd(rlang::inject(dplyr::summarise(
    frame_inner_data(), !!summary, .by = c(g, h)
  )), "error")
  expect_identical(rlang::cnd_message(margins), rlang::cnd_message(native))
})

test_that("an arrow input is left to arrow's own frame handling", {
  skip_if_suggest_absent("arrow")
  result <- summarize_with_margins(
    arrow::arrow_table(frame_inner_data()), tibble::tibble(grouping_bit(h)),
    .grouping = grouping_set(h)
  )
  expect_identical(names(result), c("h", "tibble::tibble(0L)"))
})

test_that("a call with another argument count than the caller's is kept", {
  original <- rlang::quo(data.frame(sum(dplyr::c_across(v))))
  resolved <- rlang::quo(data.frame(sum(v), 1))
  expect_identical(
    name_rewritten_frame_arguments(original, resolved, 1L), resolved
  )
})

# The margin result and dplyr's of `dots` over a data frame holding a column
# whose name is a rewritten argument's spelling, each ordered by `g` and `h`.
frame_label_results <- function(dots) {
  data <- frame_inner_data()
  data[["sum(dplyr::c_across(v))"]] <- -data$v * 10
  list(
    margins = dplyr::arrange(rlang::inject(summarize_with_margins(
      data, !!!dots, .by = "g", .grouping = grouping_set("h")
    )), .data$g, .data$h),
    native = dplyr::arrange(rlang::inject(dplyr::summarise(
      data, !!!dots, .by = c("g", "h")
    )), .data$g, .data$h)
  )
}

test_that("an argument reading a name at evaluation reads the caller's", {
  label <- "sum(dplyr::c_across(v))"
  for (dots in list(
    rlang::quos(data.frame(
      sum(dplyr::c_across(v)), n = sum(dplyr::pick(dplyr::all_of(label))[[1L]])
    )),
    rlang::quos(data.frame(
      sum(dplyr::c_across(v)),
      n = sum(dplyr::pick(dplyr::everything())[[label]])
    )),
    rlang::quos(
      `sum(dplyr::c_across(v))` = 100,
      data.frame(sum(dplyr::c_across(v)), n = get(label))
    )
  )) {
    results <- frame_label_results(dots)
    expect_identical(results$margins$n, results$native$n)
  }
})

test_that("an argument reading a label's symbol is named as dplyr names it", {
  for (summary in list(
    quote(data.frame(sum(dplyr::c_across(v)), sum(`sum(dplyr::c_across(v))`))),
    quote(data.frame(
      sum(dplyr::c_across(v)),
      sum(dplyr::c_across(`sum(dplyr::c_across(v))`))
    ))
  )) {
    results <- frame_label_results(list(summary))
    expect_identical(as.list(results$margins), as.list(results$native))
  }
})

test_that("a named argument is bound apart from a sibling spelled alike", {
  # The symbol the head would otherwise give the named third argument.
  assign(paste0("..marginplyr_frame_argument_", 3L), 5)
  results <- frame_label_results(rlang::quos(data.frame(
    sum(dplyr::c_across(v)), ..marginplyr_frame_argument_3, row.names = NULL
  )))
  expect_identical(as.list(results$margins), as.list(results$native))
})

test_that("a dots argument of data.frame() is the caller's dots", {
  summarize <- function(verb, ...) {
    verb(
      frame_inner_data(), data.frame(sum(dplyr::c_across(v)), ...),
      .by = g, .grouping = grouping_set(h)
    )
  }
  result <- summarize(summarize_with_margins, s = 7)
  expect_identical(names(result), c("g", "h", "sum.dplyr..c_across.v..", "s"))
  expect_identical(result$s, rep(7, 4L))
})

test_that("a named data.frame() argument is reserved against internal names", {
  names <- frame_inner_names(
    frame_inner_data(),
    data.frame(..marginplyr_key_1 = sum(v), sum(dplyr::c_across(w)))
  )
  expect_identical(names$margins, names$native)
})

test_that("a share reads a data.frame() column as an expanded summary", {
  expect_error(
    summarize_with_margins(
      frame_inner_data(), data.frame(a = sum(v), sum(dplyr::c_across(w))),
      p = share_of_total(a), .grouping = rollup(h)
    ),
    "expanded from a data-frame-valued summary"
  )
})
