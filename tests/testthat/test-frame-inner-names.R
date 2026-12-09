# An unnamed argument of a frame constructor in a summary is named from the
# caller's spelling when marginplyr rewrote it, as dplyr names it (#1972).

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
    quote(data.frame(vctrs::new_vctr(sum(dplyr::c_across(v)))))
  )) {
    names <- rlang::inject(frame_inner_names(frame_inner_data(), !!summary))
    expect_identical(names$margins, names$native)
  }
})

test_that("a condition under a non-literal fix.empty.names names no helper", {
  for (summary in list(
    rlang::call2(
      quote(data.frame), quote(sum(dplyr::c_across(v)) + stop("boom")),
      fix.empty.names = as.name("T")
    ),
    quote(data.frame(sum(dplyr::c_across(v)), fix.empty.names = stop("boom")))
  )) {
    margins <- rlang::catch_cnd(rlang::inject(summarize_with_margins(
      frame_inner_data(), out = !!summary, .by = g,
      .grouping = grouping_set(h)
    )), "error")
    expect_match(
      rlang::cnd_message(margins), "Caused by error:\n! boom", fixed = TRUE
    )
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
