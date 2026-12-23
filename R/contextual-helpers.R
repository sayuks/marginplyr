# Every spelling a Margin verb recognizes as a Contextual helper or as one of
# the families read alongside them, keyed by the family that decides what
# recognition does. It is the one place those names and the namespaces they may
# carry are written down, and the one place their namespace test is
# implemented. ADR 0019's *The recognized spellings live in one registry* is
# authoritative for why one place, for what it replaced, and for the
# language-capture primitives it keeps out.
#
# A family names its own spellings only where no other table already owns them.
# `share_kind_rules()` is the authoritative description of a contextual share
# and `grouping_kind_rules()` of a specification kind, so those two families
# derive; a third share helper or a sixth constructor appears here without
# being written down a second time. Read the other way, a family listing names
# outright is a family whose names exist nowhere else.
#
# Each entry is a function rather than a value, so asking about one family
# builds that family and no other. That is what keeps this module's dependency
# running the way `design/architecture.md` requires: built eagerly, a
# `grouping_helper_name()` lookup would evaluate `share_kind_rules()` and make
# the grouping-context rewrite reach into the contextual-share module for a
# fact that is not about shares, which is exactly what #179 separated. Nothing
# but the list of family names is available without naming a family, and
# `test-contextual-helpers.R` asserts the laziness rather than trusting it.
#
# `contextual` is what ADR 0019's criterion decides, and it is not a synonym
# for "read statically": the families carrying it `FALSE` are read statically
# and are still ordinary names. That ADR's *What the criterion decides* is
# authoritative for which and why.
#
# A name a family also lists in `argless_only` is recognized only in a call with
# no written argument.
static_spelling_rules <- function() {
  list(
    grouping = function() {
      list(
        namespaces = "marginplyr",
        contextual = TRUE,
        names = c("grouping_bit", "grouping_id")
      )
    },
    share = function() {
      list(
        namespaces = "marginplyr",
        contextual = TRUE,
        names = vapply(share_kind_rules(), `[[`, character(1), "helper")
      )
    },
    selection = function() {
      list(
        namespaces = "dplyr",
        contextual = TRUE,
        names = c("across", "if_any", "if_all", "pick", "c_across")
      )
    },
    # tidyselect exports `where()` and dplyr re-exports it, so both qualifiers
    # name the same function. Which owners a spelling has is a property of the
    # spelling, and this is the one place it is recorded. tidyselect leads
    # because it defines the function, which is the rule the canonical
    # qualifier below reads.
    #
    # Only `qualify_static_spelling()` writes a qualifier back, and only for
    # the `selection` family; the marginplyr-owned families are rewritten away
    # entirely and a refused spelling never runs, so three of the five need no
    # qualifier either. What is peculiar to `where` is what happens in the
    # positions this family does *not* decide.
    #
    # It is read here only to refuse it -- a contextual share's `across()`
    # selects among preceding summaries by name, and a type predicate has
    # nothing to test there -- and every other `where()` a caller writes is
    # left to execute, reaching `tidyselect::eval_select()`, which binds the
    # name in the selection mask itself. So a caller binding loses to
    # tidyselect rather than to anything written here, which makes it the one
    # entry in this table whose promise another package's code keeps.
    # `test-contextual-helpers.R` asserts it for that reason.
    predicate = function() {
      list(
        namespaces = c("tidyselect", "dplyr"),
        contextual = TRUE,
        names = "where"
      )
    },
    refused = function() {
      list(
        namespaces = "dplyr",
        contextual = TRUE,
        names = c(
          "cur_group",
          "cur_group_id",
          "cur_group_rows",
          "cur_data",
          "cur_data_all",
          "group_indices"
        ),
        argless_only = "group_indices"
      )
    },
    grouping_constructor = function() {
      list(
        namespaces = "marginplyr",
        contextual = FALSE,
        names = grouping_constructor_names()
      )
    },
    tibble_frame = function() {
      list(
        namespaces = c("tibble", "dplyr"),
        contextual = FALSE,
        names = c("tibble", "data_frame")
      )
    },
    base_frame = function() {
      list(
        namespaces = "base",
        contextual = FALSE,
        names = "data.frame"
      )
    },
    # The pipes ADR 0019's *Amendment: independent data-mask ownership* reads
    # as supplying the input of the operation on their right.
    data_pipe = function() {
      list(
        namespaces = c("magrittr", "dplyr"),
        contextual = FALSE,
        names = c("%>%", "%!>%", "%T>%", "%<>%")
      )
    },
    # The dplyr verbs ADR 0019's *Amendment: independent data-mask ownership*
    # selects, each with its input formal. `test-nested-data-masks.R` holds this
    # list and `tidyr_mask`: against written sets in "the nested-verb registry
    # names every data-mask verb", and against both packages' exports in "each
    # table function dplyr and tidyr export is classified". "each export dplyr
    # documents as masking is registered" holds this one against its help pages.
    dplyr_mask = function() {
      scoped <- c(
        "mutate", "transmute", "summarise", "summarize", "filter", "arrange",
        "group_by", "distinct", "select", "rename"
      )
      inputs <- c(
        mask_inputs(".data", c(
          "mutate", "transmute", "summarise", "summarize", "reframe",
          "filter", "filter_out", "arrange", "group_by", "distinct",
          "select", "rename", "rename_with", "relocate", "pull", "slice",
          "slice_head", "slice_tail", "slice_min", "slice_max",
          "slice_sample", "nest_by", "do", "group_by_prepare",
          "distinct_prepare"
        )),
        mask_inputs(".tbl", c(
          "group_nest", "group_split",
          paste0(rep(scoped, each = 3L), c("_all", "_at", "_if"))
        )),
        mask_inputs("x", c(
          "count", "tally", "add_count", "add_tally", "top_n", "top_frac",
          "ungroup"
        )),
        mask_inputs("tbl", c("sample_n", "sample_frac")),
        mask_inputs("data", "rowwise")
      )
      list(
        namespaces = "dplyr",
        contextual = FALSE,
        inputs = inputs,
        names = names(inputs)
      )
    },
    tidyr_mask = function() {
      inputs <- mask_inputs("data", c("uncount", "unnest", "unnest_legacy"))
      list(
        namespaces = "tidyr",
        contextual = FALSE,
        inputs = inputs,
        names = names(inputs)
      )
    },
    # tidyr's verbs whose arguments are masked by a value rather than by
    # their spelling (ADR 0019, *Amendment: independent data-mask ownership*).
    # Absent from `independent_mask_input()`: none owns an argument.
    tidyr_class_mask = function() {
      inputs <- mask_inputs(
        "data", c("expand", "complete", "expand_", "complete_")
      )
      list(
        namespaces = "tidyr",
        contextual = FALSE,
        inputs = inputs,
        names = names(inputs)
      )
    },
    # dplyr's verbs that pass their dots on to a function, so which mask
    # evaluates them depends on its value (ADR 0019, *Amendment: independent
    # data-mask ownership*). `formals` holds each verb's formals before and
    # after `...`. Absent from `independent_mask_input()`: neither owns an
    # argument.
    dplyr_function_dots = function() {
      formals <- list(
        with_groups = list(
          before = c(".data", ".groups", ".f"), after = character(0)
        ),
        group_modify = list(before = c(".data", ".f"), after = ".keep")
      )
      list(
        namespaces = "dplyr",
        contextual = FALSE,
        formals = formals,
        names = names(formals)
      )
    },
    margin_mask = function() {
      inputs <- mask_inputs(".data", c(
        "summarize_with_margins", "summarise_with_margins",
        "expand_with_margins", "nest_with_margins", "nest_by_with_margins",
        "inspect_grouping"
      ))
      list(
        namespaces = "marginplyr",
        contextual = FALSE,
        inputs = inputs,
        names = names(inputs)
      )
    }
  )
}

# The input formal of each independent data-mask operation, keyed by its name.
mask_inputs <- function(formal, operations) {
  rlang::set_names(rep(formal, length(operations)), operations)
}

# Arguments owned by an independent data-mask operation. Its input is evaluated
# in the enclosing scope; the remaining arguments belong to the nested call
# (ADR 0019, *Amendment: independent data-mask ownership*).
independent_mask_call_parts <- function(expr) {
  if (isTRUE(static_head_facts(expr)$whole)) {
    return(rep(FALSE, length(expr) - 1L))
  }
  args <- static_call_args(expr)
  owned <- rep(FALSE, length(args))
  formal <- independent_mask_input(expr)
  if (!is.null(formal)) {
    owned[] <- TRUE
    input <- input_argument_index(args, formal)
    if (input > 0L) owned[[input]] <- FALSE
  } else if (identical(piped_mask_input(expr), "inserted")) {
    # A pipe supplies the input implicitly; its RHS arguments belong to the
    # nested operation even when the first written argument is a selection.
    owned[[2L]] <- TRUE
  }
  owned
}

# How a data pipe gives the recognized operation on its right its input:
# `"inserted"` where magrittr inserts the left side, `"written"` where the
# operation writes `.` itself, so nothing is inserted and the operation is read
# as the bare call it then is (#1989), and `NULL` where `expr` is not a data
# pipe into a recognized operation. A parenthesized right-hand side is applied
# rather than inserted into, which ADR 0019 places apart; it stays
# `"inserted"`.
piped_mask_input <- function(expr) {
  if (is.null(static_spelling_name(expr, "data_pipe"))) {
    return(NULL)
  }
  args <- static_call_args(expr)
  if (length(args) != 2L || is.null(independent_mask_input(args[[2L]]))) {
    return(NULL)
  }
  if (!is_parenthesized(args[[2L]]) && writes_dot_argument(args[[2L]])) {
    return("written")
  }
  "inserted"
}

# Whether `call`, the right-hand side of a data pipe, writes `.` as a direct
# argument, which is what stops magrittr inserting its left side.
writes_dot_argument <- function(call) {
  any(vapply(static_call_args(call), identical, logical(1), quote(.)))
}

# The position in `args` of the argument R matches to an operation's input
# formal, its first, and `0L` where the call writes none.
input_argument_index <- function(args, formal) {
  arg_names <- argument_names(args)
  input <- match(formal, arg_names, nomatch = 0L)
  if (input == 0L) {
    input <- match(TRUE, nzchar(arg_names) & startsWith(formal, arg_names),
                   nomatch = 0L)
  }
  if (input == 0L) input <- match("", arg_names, nomatch = 0L)
  input
}

# The input formal of a statically named independent data-mask operation, or
# `NULL` where the call names none.
independent_mask_input <- function(expr) {
  if (isTRUE(static_head_facts(expr)$whole)) {
    return(NULL)
  }
  for (family in c("margin_mask", "dplyr_mask", "tidyr_mask")) {
    name <- static_spelling_name(expr, family)
    if (!is.null(name)) {
      return(static_spelling_rule(family)$inputs[[name]])
    }
  }
  NULL
}

# The family names, which is everything available without naming one. Reading
# them costs no domain module, which is the property the laziness above exists
# to give.
static_spelling_families <- function() {
  names(static_spelling_rules())
}

# An invariant rather than a Package condition (ADR 0015): a family name is
# written in this package's own source, so an unknown one is a typo in a call
# no caller can reach and not something a caller can rewrite.
#
# A family that writes its own names out is built once a session. One that
# derives them from another table is built whenever it is asked for.
static_spelling_rule <- function(family) {
  rule <- static_spelling_kept[[family]]
  if (!is.null(rule)) {
    return(rule)
  }
  build <- static_spelling_rules()[[family]]
  if (is.null(build)) {
    stop("Unknown static-spelling family: ", family, call. = FALSE)
  }
  rule <- build()
  if (!family %in% derived_spelling_families()) {
    static_spelling_kept[[family]] <- rule
  }
  rule
}

static_spelling_kept <- new.env(parent = emptyenv())

# The families whose names another table owns.
derived_spelling_families <- function() c("share", "grouping_constructor")

static_spelling_names <- function(family) {
  unname(static_spelling_rule(family)$names)
}

static_spelling_namespaces <- function(family) {
  static_spelling_rule(family)$namespaces
}

# Whether a search of `expr` for a name of these families could answer one,
# read from the names `expr` spells. `FALSE` rules the search out; `TRUE`
# leaves it to the search, which also reads where each name is written.
may_spell_family <- function(expr, families) {
  spelled <- spelled_names(expr)
  is.null(spelled) ||
    any(unlist(lapply(families, static_spelling_names)) %in% spelled)
}

# The one qualifier a rewrite writes back, where a family has more than one
# owner. It is the first, and the order is the table's rather than incidental:
# a family lists the package that defines the function first and its
# re-exporters after, so `where` is written back as `tidyselect::where` and not
# as `dplyr::where`. Nothing but `qualify_static_spelling()` needs this --
# recognition accepts every owner -- and naming it is what stops the choice
# living as an unexplained `[[1L]]` at the one site that makes it.
static_spelling_qualifier <- function(family) {
  static_spelling_namespaces(family)[[1L]]
}

# The families whose spellings are Contextual helpers. Tests derive from this
# rather than from the whole table, because the assertion that separates the
# two is exactly that a caller binding cannot win: for a constructor it can,
# and asserting otherwise would assert the opposite of ADR 0019.
contextual_helper_families <- function() {
  families <- static_spelling_families()
  contextual <- vapply(
    families,
    function(family) static_spelling_rule(family)$contextual,
    logical(1)
  )
  unname(families[contextual])
}

# The spelling this call is recognized as within one family, or `NULL` where it
# is not one. Recognition is the name matching and the namespace being absent
# or an owner of that name; any other qualifier is another package's function
# and passes through to ordinary evaluation, where R answers it. A name in the
# family's `argless_only` also needs an empty argument list.
#
# Asked of any expression, not only of a call: a node that is no call has no
# name, and no name matches.
static_spelling_name <- function(expr, family) {
  facts <- static_head_facts(expr)
  if (!is.null(facts) && !family %in% facts$families) {
    return(NULL)
  }
  name <- static_call_name(expr)
  if (is.null(name)) {
    return(NULL)
  }
  rule <- static_spelling_rule(family)
  if (!name %in% rule$names) {
    return(NULL)
  }
  namespace <- static_call_ns(expr)
  if (!is.null(namespace) && !namespace %in% rule$namespaces) {
    return(NULL)
  }
  if (name %in% rule$argless_only && length(static_call_args(expr)) > 0L) {
    return(NULL)
  }
  name
}

is_static_spelling_call <- function(expr, family, name) {
  identical(static_spelling_name(expr, family), name)
}

# Whether a call is recognized in either frame family. The output-name reader
# uses the recognized constructor's own formals to exclude controls.
is_any_static_spelling_call <- function(expr, families) {
  any(vapply(
    families,
    function(family) !is.null(static_spelling_name(expr, family)),
    logical(1)
  ))
}

# The name a function *reference* is recognized as, for the one position that
# takes a helper by value rather than by call: an `across()` `.fns` argument
# written as `share_of_total` or as `marginplyr::share_of_total`. The namespace
# rule is the same one calls follow, and reading it from the same table is what
# keeps a reference position from drifting away from the call position.
#
# Redundant parentheses are read through here for the same reason they are read
# through in a call head: `(share_of_total)` is the value `share_of_total` is,
# so refusing it while accepting the call spelling would leave one position out
# of the rule the rest of the registry follows (#178).
#
# By recursion rather than by rebinding `expr`, which is an argument the caller
# may have left empty -- an `across()` written `across(units, )` reaches here
# with R's missing marker, and assigning that to a local raises
# `missingArgError` on the next read of it (#174).
#
# What stops the recursion is the guard rather than the branches below it, so
# the guard is `is_parenthesized()`: the same argument may be a pair wrapping
# the empty one, `unparenthesized_value()` stops at such a pair rather than
# unwrapping to it, and under `is_redundant_parens()` this restarted on the
# node it was called with (#349).
static_spelling_reference_name <- function(expr, family) {
  if (!is.null(static_head_facts(expr))) {
    return(NULL)
  }
  if (is_parenthesized(expr)) {
    return(static_spelling_reference_name(
      unparenthesized_value(expr),
      family
    ))
  }
  if (rlang::is_symbol(expr)) {
    name <- rlang::as_name(expr)
  } else if (
    rlang::is_call(expr, "::") &&
      length(expr) == 3L &&
      rlang::is_symbol(expr[[2L]]) &&
      rlang::as_name(expr[[2L]]) %in% static_spelling_namespaces(family) &&
      rlang::is_symbol(expr[[3L]])
  ) {
    name <- rlang::as_name(expr[[3L]])
  } else {
    return(NULL)
  }
  if (!name %in% static_spelling_names(family)) {
    return(NULL)
  }
  name
}

# The recognized call written so that nothing but the owning package's function
# can run it. ADR 0019's rule has a consequence beyond naming: a spelling read
# statically has to execute as the code that was read, or a rule is checked
# against an expression that never runs -- which is what a shadowed `across()`
# did, evaluating the caller's function underneath a grouping-column exclusion
# check that had already passed on dplyr's (#172).
#
# Qualifying the head is what closes it, and it closes every position at once.
# `dplyr:::summarise_cols()` expands `pick()` syntactically wherever it appears
# but expands `across()` only in an unnamed top-level dot, so every summary a
# Margin verb stages -- all of them named -- reached the data mask with its head
# resolved by ordinary lexical lookup. A qualified head is out of reach of any
# binding there, and neither static expansion notices the difference: both
# accept an absent or `dplyr` qualifier, as does dbplyr's `partial_eval()`,
# which matches these names without examining the qualifier at all.
#
# The rebuild goes through `rebuild_static_call()` rather than through
# `expr[[1L]] <-` for the reason that function's own comment gives: the two
# spellings a walk reaches for are the ones rlang soft-deprecated on a quosure.
# No quosure reaches here -- `static_call_name()` answers a `~` call as no name,
# so recognition never fires on one -- but routing every rebuild through one
# function is what makes that rule checkable rather than remembered.
qualify_static_spelling <- function(expr, family, name) {
  head <- rlang::call2(
    "::",
    rlang::sym(static_spelling_qualifier(family)),
    rlang::sym(name)
  )
  # Recognition read through the caller's pair around the head, and one pair
  # goes back around the qualified head however many stood there (ADR 0019,
  # *a rebuilt call keeps the caller's pair*).
  if (is_parenthesized(static_call_head(expr))) {
    head <- rlang::call2("(", head)
  }
  rebuild_static_call(expr, static_call_args(expr), head = head)
}
