# Removing a name a function literal captured reads that name (ADR 0010).

captured_removal_data <- function() {
  data.frame(g = c("a", "b"), x = c(1, 3), prior = c(10, 20))
}

test_that("removing a captured alias reads it whatever value is called", {
  call_value <- local(function(x) function() 7, envir = new.env())
  rebind <- function(...) get("x", envir = parent.frame())
  # Only the planning walk sees these: each refusal precedes evaluation, so
  # the closure environments above are never written.
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      f <- function() sum(prior)
      `function` <- function(...) f
      h <- function() 7
      rm(prior)
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      assign("function", rebind, envir = environment(call_value))
      h <- call_value(f)
      rm(prior)
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      assign(paste0("y", "z"), 1)
      h <- f
      rm(prior)
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      g <- function(x) {
        force(x)
        function() 7
      }
      h <- g(f)
      rm(prior)
      environment(h)$x()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      g <- function(x) {
        force(x)
        function() 7
      }
      h <- g(f)
      rm(prior)
      environment(h)[["x"]]()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      g <- function(x) {
        force(x)
        function() 7
      }
      h <- g(f)
      rm(prior)
      get("x", environment(h))()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      s <- structure(1, store = new.env())
      attr(s, "store")$f <- f
      rm(prior)
      attr(s, "store")$f()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      h <- mget("f")[[1]]
      rm(prior)
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      e <- environment()
      rm(prior)
      e$f()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      l <- as.list(environment())
      rm(prior)
      l$f()
    })(1)
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("an earlier summary's write leaves a captured removal refused", {
  data <- captured_removal_data()
  call_value <- local(function(x) function() 7, envir = new.env())
  rebind <- function(...) get("x", envir = parent.frame())
  for (kind in c("parent", "total")) {
    share <- rlang::call2(paste0("share_of_", kind), quote(value))
    expect_error(
      summarize_with_margins(
        data, prior = sum(x),
        s = {
          assign("function", rebind, envir = environment(call_value))
          1
        },
        value = (function(prior) {
          f <- function() sum(prior)
          h <- call_value(f)
          rm(prior)
          h()
        })(1),
        total = !!share,
        .grouping = rollup("g")
      ),
      "depends on earlier summary alias `prior`", class = "marginplyr_error"
    )
  }
  expect_null(environment(call_value)[["function"]])
})

test_that("closures returned by functionals stay refused after removal", {
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      l <- lapply(1, function(i) function() sum(prior))
      rm(prior)
      l[[1]]()
    })(1),
    (function(prior) {
      l <- Map(function(i) function() sum(prior), 1)
      rm(prior)
      l[[1]]()
    })(1)
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("unreadable removals and replaced enclosures read captured aliases", {
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      f <- function() sum(prior)
      rm(prior)
      7
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      rm(list = ls())
      7
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      name <- "prior"
      rm(list = name)
      7
    })(1),
    {
      h <- (function(prior) function() sum(prior))(1)
      rm("prior", envir = environment(h))
      h()
    },
    (function(prior) {
      f <- function() sum(prior)
      h <- mget("f")[[1]]
      environment(h) <- parent.env(environment())
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      h <- mget("f")[[1]]
      base::environment(h) <- parent.env(environment())
      h()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      `environment<-`(f)
      7
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      parent.env(environment()) <- baseenv()
      7
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      f <- do.call("environment<-", list(f, parent.env(environment())))
      f()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      arguments <- list(f, parent.env(environment()))
      f <- do.call("environment<-", arguments)
      f()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      h <- mget("f")[[1]]
      local(rm("prior", envir = parent.frame(2)))
      h()
    })(1)
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("removals named only by their target read captured aliases", {
  outside <- new.env()
  expect_share_dependencies(captured_removal_data(), list(
    rlang::quo((function(prior) {
      f <- function() sum(prior)
      rm("prior", envir = outside)
      7
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      drop <- function(...) rm(..., envir = parent.frame())
      drop(prior)
      7
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      drop <- function() rm(prior, inherits = TRUE)
      drop()
      7
    })(1)),
    quote((function(prior) {
      key <- "prior"
      f <- function() sum(get(key))
      rm(prior)
      7
    })(1))
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("a local rm or independent reparenting keeps a capture shareable", {
  outside <- new.env()
  expect_share_dependency_values(captured_removal_data(), list(
    quote((function(prior) {
      f <- function() sum(prior)
      rm <- function(...) NULL
      rm(prior)
      f()
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      `environment<-` <- function(fun, value) fun
      environment(f) <- emptyenv()
      f()
    })(1)),
    rlang::quo((function(prior) {
      f <- function() sum(prior)
      parent.env(outside) <- baseenv()
      f()
    })(1))
  ), 1)
})

test_that("capture alone and removal alone leave a source shareable", {
  call_value <- local(function(x) function() 7, envir = new.env())
  data <- captured_removal_data()
  expect_share_dependency_values(data, alist(
    (function(p) {
      f <- function() sum(p)
      assign(paste0("y", "z"), 1)
      h <- f
      h()
    })(1),
    (function(prior) {
      f <- function() 1
      rm(prior)
      f()
    })(1)
  ), 1)
  expect_share_dependency_values(data, list(rlang::quo((function(prior) {
    f <- function() sum(prior)
    h <- call_value(f)
    h()
  })(1))), 7)
})

test_that("rlang removals and enclosure setters read as their base spellings", {
  env_unbind <- rlang::env_unbind
  zap <- rlang::zap
  expect_share_dependencies(captured_removal_data(), list(
    quote((function(prior) {
      rlang::env_unbind(environment(), "prior")
      sum(prior)
    })(1)),
    rlang::quo((function(prior) {
      env_unbind(nms = "prior")
      sum(prior)
    })(1)),
    quote((function(prior) {
      key <- "prior"
      rlang::env_unbind(environment(), key)
      sum(prior)
    })(1)),
    quote((function(prior) {
      rlang::env_bind(environment(), prior = rlang::zap())
      sum(prior)
    })(1)),
    rlang::quo((function(prior) {
      rlang::env_bind(environment(), prior = zap())
      sum(prior)
    })(1)),
    quote((function(prior) {
      rlang::env_bind(environment(), !!!list(prior = rlang::zap()))
      sum(prior)
    })(1)),
    rlang::expr((function(prior) {
      rlang::env_bind(environment(), !!!list(prior = rlang::zap()))
      sum(prior)
    })(1)),
    rlang::expr((function(prior) {
      rlang::env_poke(environment(), "prior", !!rlang::zap())
      sum(prior)
    })(1)),
    quote((function(prior) {
      rlang::env_bind(environment(), prior = if (TRUE) rlang::zap())
      sum(prior)
    })(1)),
    quote((function(prior) {
      rlang::env_poke(environment(), "prior", rlang::zap())
      sum(prior)
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      drop <- function(...) rlang::env_bind(parent.frame(), ...)
      drop(prior = rlang::zap())
      7
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      rlang::env_unbind(environment(), "prior")
      7
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      rlang::fn_env(f) <- parent.env(environment())
      f()
    })(1)),
    quote((function(prior) {
      f <- function() sum(prior)
      f <- rlang::set_env(f, parent.env(environment()))
      f()
    })(1)),
    quote((function(prior) {
      f <- local(function() sum(prior))
      rlang::env_poke_parent(environment(f), parent.env(environment()))
      f()
    })(1))
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("rlang's scoped and active binders given zap() remove (#1822)", {
  reads <- alist(
    (function(prior) {
      f <- function() sum(prior)
      rlang::local_bindings(prior = rlang::zap())
      f()
    })(1),
    (function(prior) {
      rlang::local_bindings(prior = rlang::zap())
      sum(prior)
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      rlang::local_bindings(prior = rlang::zap())
      7
    })(1),
    (function(prior) {
      rlang::local_bindings(prior = rlang::zap(), .env = environment())
      sum(prior)
    })(1),
    (function(prior) {
      rlang::local_bindings(prior = rlang::zap(), .frame = environment())
      sum(prior)
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      rlang::with_bindings(f(), prior = rlang::zap())
    })(1),
    # `.expr` runs after the removal.
    (function(prior) rlang::with_bindings(sum(prior), prior = rlang::zap()))(1),
    (function(prior) {
      rlang::with_bindings(.expr = sum(prior), prior = rlang::zap())
    })(1),
    {
      prior <- 1
      rlang::with_bindings(sum(prior), prior = rlang::zap())
    },
    (function(prior) {
      rlang::env_bind_active(environment(), prior = rlang::zap())
      sum(prior)
    })(1)
  )
  expect_share_dependencies(
    captured_removal_data(), reads,
    reverse_message = "depends on earlier summary alias `prior`"
  )
  skip_if_suggest_absent("data.table")
  expect_share_dependencies(
    data.table::as.data.table(captured_removal_data()), reads,
    reverse_message = "depends on earlier summary alias `prior`"
  )
})

# Each source, as `value` after any summaries in `...`, computes `expected`
# under both share helpers.
expect_share_source_values <- function(data, sources, expected, ...) {
  for (kind in c("parent", "total")) {
    share <- rlang::call2(paste0("share_of_", kind), quote(value))
    for (source in sources) {
      result <- summarize_with_margins(
        data, ..., value = !!source, total = !!share,
        .grouping = rollup("g")
      )
      expect_equal(result$value, expected)
    }
  }
}

test_that("rlang removals without a captured alias stay shareable", {
  data <- data.frame(g = c("a", "b"), x = c(10, 20))
  expect_share_source_values(data, alist(
    (function(p) {
      rlang::env_unbind(environment(), "p")
      sum(x)
    })(1)
  ), c(10, 20, 30))
  expect_share_dependency_values(captured_removal_data(), alist(
    (function(prior) {
      env_unbind <- function(...) NULL
      env_unbind(environment(), "prior")
      prior
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      f <- rlang::set_env(f)
      f()
    })(1)
  ), 1)
  expect_share_dependency_values(captured_removal_data(), alist(
    (function(prior) {
      rlang::env_bind(environment(), prior = 2)
      prior
    })(1)
  ), 2)
})

test_that("rlang's scoped binders keep values that remove nothing", {
  expect_share_dependency_values(captured_removal_data(), alist(
    (function(prior) {
      f <- function() sum(prior)
      rlang::local_bindings(prior = 2)
      f()
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      rlang::with_bindings(f(), prior = 2)
    })(1),
    (function(prior) rlang::with_bindings(sum(prior), prior = 2))(1),
    (function(prior) {
      rlang::env_bind_active(environment(), prior = function() 2)
      prior
    })(1)
  ), 2)
  data <- data.frame(g = c("a", "b"), x = c(10, 20))
  expect_share_source_values(data, alist(
    (function(p) {
      rlang::local_bindings(p = rlang::zap())
      sum(x)
    })(1),
    (function(p) {
      rlang::with_bindings(sum(x), p = rlang::zap())
    })(1)
  ), c(10, 20, 30))
})

test_that("a removal or setter held as a value is not followed (#1652)", {
  # The walk does not follow a function held as a value, so these sources
  # stay accepted and read the earlier alias.
  data <- data.frame(g = c("a", "b"), prior = c(1, 3), x = c(10, 20))
  expect_share_source_values(data, alist(
    (function(prior) {
      r <- rm
      r(prior)
      sum(prior)
    })(1),
    (function(prior) {
      Map(rm, list = "prior", envir = list(environment()))
      sum(prior)
    })(1),
    (function(prior) {
      f <- function() sum(prior)
      se <- `environment<-`
      f <- se(f, parent.env(environment()))
      f()
    })(1)
  ), c(10, 20, 30), prior = sum(x))
})

test_that("a caller removal passed through a stock functional counts", {
  # The removal is attributed where the closure is created (ADR 0010).
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      box <- lapply(list(function() rm("prior", envir = parent.frame())),
                    identity)
      box[[1L]]()
      sum(prior)
    })(1),
    (function(prior) {
      f <- Reduce(identity, list(function() {
        rm("prior", envir = parent.frame())
      }))
      f()
      sum(prior)
    })(1)
  ), reverse_message = "depends on earlier summary alias `prior`")
})

test_that("a caller removal counts where its closure is created", {
  # Extracted as a value, the closure is never seen invoked (ADR 0010). From
  # its creation it may remove `prior` from any frame, so a later binding or a
  # call by name from another frame does not keep the formal (#130).
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      r <- function() rm("prior", envir = parent.frame())
      h <- mget("r")[[1L]]
      h()
      sum(prior)
    })(1),
    (function(prior) {
      r <- function() rm("prior", envir = parent.frame())
      h <- environment()$r
      h()
      sum(prior)
    })(1),
    (function(prior) {
      r <- function() eval(quote(rm("prior")), parent.frame())
      h <- mget("r")[[1L]]
      h()
      sum(prior)
    })(1),
    (function(prior) {
      r <- function() {
        q <- function() rm("prior", envir = parent.frame(2L))
        q()
      }
      h <- environment()$r
      h()
      sum(prior)
    })(1),
    (function() {
      r <- function() rm("prior", envir = parent.frame())
      prior <- 2
      h <- mget("r")[[1L]]
      h()
      sum(prior)
    })(),
    (function(prior) {
      remove_prior <- function() rm("prior", envir = parent.frame())
      (function(prior) remove_prior())(2)
      sum(prior)
    })(1)
  ), reverse_message = "depends on earlier summary alias `prior`")
  data <- data.frame(g = c("a", "b"), x = c(10, 20))
  expect_share_source_values(data, alist(
    (function(p) {
      r <- function() rm("p", envir = parent.frame())
      sum(x)
    })(1)
  ), c(10, 20, 30))
})

test_that("a closure removing only from its own frame keeps the caller's", {
  data <- data.frame(g = c("a", "b"), prior = c(1, 3), x = c(10, 20))
  expect_share_source_values(data, alist(
    (function(prior) {
      r <- function() rm(list = ls())
      h <- mget("r")[[1L]]
      h()
      sum(prior)
    })(1)
  ), c(1, 1, 1), prior = sum(x))
})

test_that("an empty argument in an rlang binding call is not read", {
  data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
  m <- matrix(1:4, 2)
  env <- rlang::env()
  summaries <- rlang::exprs(
    rlang::env_bind(env, y = m[, 1]),
    rlang::env_bind(env, y = list(m[, 1], rlang::zap())),
    rlang::env_poke(env, "y", m[, 1]),
    rlang::env_bind(env, y = switch("a", a = , b = 1)),
    # jarl-ignore missing_argument: The trailing comma is the input under test.
    rlang::env_bind(env, y = 1, ),
    rlang::local_bindings(y = m[, 1], .env = env),
    rlang::with_bindings(sum(v), y = m[, 1], .env = env),
    rlang::env_bind_active(env, y = function() m[, 1])
  )
  for (binding in summaries) {
    result <- summarize_with_margins(
      data, n = {
        !!binding
        sum(v)
      }, .by = g
    )
    expect_identical(result$n, c(3, 4))
  }
})

test_that("a zap beside an empty argument removes the captured alias", {
  expect_share_dependencies(captured_removal_data(), alist(
    (function(prior) {
      rlang::env_bind(environment(), prior = rlang::zap(), )
      sum(prior)
    })(1),
    (function(prior) {
      rlang::env_poke(
        environment(), "prior", switch("a", a = , b = rlang::zap())
      )
      sum(prior)
    })(1)
  ))
})

test_that("an empty argument alone does not remove the bound name", {
  m <- matrix(1:4, 2)
  expect_share_dependency_values(captured_removal_data(), rlang::quos(
    (function(prior) {
      rlang::env_bind(environment(), prior = m[, 1])
      sum(prior)
    })(1),
    (function(prior) {
      rlang::env_bind(environment(), prior = 3, )
      sum(prior)
    })(1)
  ), 3)
})
