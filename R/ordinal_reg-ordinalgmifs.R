#' @name ordinalgmifs_wrapper
#'
#' @title Fit and prediction wrappers for `ordinalgmifs`
#'
#' @description Fit and predict [`ordinalgmifs`][ordinalgmifs::ordinalgmifs]
#'   models from parsnip-standard arguments.
#'
#' @param formula The formula to pass.
#' @param data The data frame to pass.
#' @param x Penalized predictors. `NULL`, a character vector of column names in
#'   `data`, or a matrix or data frame with column names. Factor and character
#'   columns are expanded to full sets of indicator columns before fitting;
#'   their generated names are used internally and reused at prediction.
#' @param probability.model The odds-link family; either a standardized dial
#'   value (`"cumulative_link"`, `"adjacent_categories"`, `"stopping_ratio"`,
#'   `"stereotype"`) or an `ordinalgmifs` native value (`"Cumulative"`,
#'   `"AdjCategory"`, `"ForwardCR"`, `"BackwardCR"`, `"Stereotype"`).
#' @param link The ordinal link function; either a standardized dial value (e.g.
#'   `"logistic"`, `"probit"`, `"cloglog"`, `"loge"`) or an `ordinalgmifs`
#'   native value (e.g. `"logit"`, `"probit"`, `"cloglog"`, `"loge"`).
#' @param reverse Logical; whether to use the backward rather than forward
#'   stopping-ratio model. Only compatible with `odds_link = "stopping_ratio"`
#'   and with the `probability.model` values `"ForwardCR"` and `"BackwardCR"`.
#' @param ... Additional arguments to pass to [ordinalgmifs::ordinalgmifs()] or
#'   [ordinalgmifs::predict.ordinalgmifs()].
#' @param model.select The model selection rule used during prediction.
#' @param object A fitted `ordinalgmifs` object.
#' @param newdata A data frame of predictors.
#' @param call The execution environment of a currently running function.
#'
#' @details The fit wrapper matches standardized `ordinal_link`, `odds_link`,
#'   and `reverse` values to native [ordinalgmifs::ordinalgmifs()] arguments and
#'   stores the penalized predictor names, prediction formula, and other
#'   properties The prediction wrapper restores these properties and delegates
#'   to [ordinalgmifs::predict.ordinalgmifs()] via `stats::predict()`.
#'
#'   Predictors in both `formula` and `x` are removed from `x` with a warning.
#'   If `x` is a single penalized column, a constant-zero column is added to
#'   prevent a native `ordinalgmifs()` error; its name is stored and reused at
#'   prediction.
#'
#'   Some combinations of `probability.model` and `link` are rejected, while
#'   others warn and continue with the link supported by `ordinalgmifs`; these
#'   wrappers do not validate model and link compatibility in advance.
#'
#'   The continuation-ratio family in `ordinalgmifs` corresponds to the
#'   stopping-ratio family in `VGAM` and `ordinalNet`. The wrapper preserves the
#'   native `"ForwardCR"` and `"BackwardCR"` values, converts the
#'   [parsnip::ordinal_reg()] value `"stopping_ratio"` to one of them based on
#'   `reverse`, and rejects `"continuation_ratio"`. `reverse` is non-native and
#'   errs with any other odds link.
#'
#' @returns `ordinalgmifs_wrapper()` returns an object of class `ordinalgmifs`
#'   as returned by [ordinalgmifs::ordinalgmifs()].
#'   `predict_ordinalgmifs_wrapper()` returns a list with predicted class
#'   probabilities and classes.
#'
#' @examplesIf rlang::is_installed("MASS") && rlang::is_installed("ordinalgmifs")
#' house_data <-
#'   MASS::housing[rep(seq(nrow(MASS::housing)), MASS::housing$Freq), -5]
#' set.seed(34091)
#' ho <- sample(nrow(house_data), nrow(house_data) / 100)
#' house_train <- house_data[-ho, , drop = FALSE]
#' house_test <- house_data[ho, , drop = FALSE]
#' # fit wrapper
#' ( fit <- ordinalgmifs_wrapper(
#'   Sat ~ Cont,
#'   data = house_train,
#'   x = c("Type", "Infl"),
#'   probability.model = "stereotype",
#'   epsilon = .05
#' ) )
#' # predict wrapper
#' predict_ordinalgmifs_wrapper(fit, house_test)
#'
#' @keywords internal
NULL

#' @rdname ordinalgmifs_wrapper
#' @export
ordinalgmifs_wrapper <- function(
  formula,
  data,
  x = NULL,
  probability.model = "Cumulative",
  link = "logit",
  reverse = FALSE,
  ...,
  model.select = "AIC",
  call = rlang::caller_env()
) {
  rlang::check_installed("ordinalgmifs")
  probability.model <-
    match_odds_link_ordinalgmifs(probability.model, reverse, call = call)
  link <- match_ordinal_link_ordinalgmifs(link, call = call)

  labels <- attr(stats::terms(formula, data = data), "term.labels")
  x_terms <- ordinalgmifs_x_names(x, data, call = call)
  overlap <- intersect(labels, x_terms)
  if (length(overlap) > 0L) {
    cli::cli_warn(
      c(
        "{.arg x} predictors {.val {overlap}} also appear in {.arg formula}.",
        "i" = "They were removed from {.arg x} and kept unpenalized."
      ),
      call = call
    )
    x <- ordinalgmifs_x_remove(x, overlap)
  }

  translated <- ordinalgmifs_x_translate(x, data, call = call)
  x_matrix <- translated$matrix

  # prevent native "non-conformable arguments" error due to single-column `x`
  x_zero <- NULL
  if (! is.null(x_matrix) && ncol(x_matrix) == 1L) {
    used <- c(names(data), labels, x_terms, colnames(x_matrix))
    x_zero <- utils::tail(make.unique(c(used, ".zero")), 1L)
    x_matrix <- cbind(x_matrix, 0)
    colnames(x_matrix) <- c(colnames(translated$matrix), x_zero)
  }

  split <- ordinalgmifs_formula_split(formula, data)

  cl <- rlang::call2(
    .fn = "ordinalgmifs",
    .ns = "ordinalgmifs",
    formula = split$formula,
    data = data,
    x = x_matrix,
    probability.model = probability.model,
    link = link,
    ...
  )
  fit <- rlang::eval_tidy(cl)

  # relay metadata to `predict()` method
  fit$.ordered_x_names <- colnames(translated$matrix)
  fit$.ordered_x_terms <- translated$terms
  fit$.ordered_x_levels <- translated$levels
  fit$.ordered_x_zero <- x_zero
  fit$.ordered_neww <- split$neww
  fit$.ordered_model_select <- model.select

  fit
}

#' @rdname ordinalgmifs_wrapper
#' @export
predict_ordinalgmifs_wrapper <- function(object, newdata, ...) {
  rlang::check_installed("ordinalgmifs")
  dots <- list(...)

  if ("model.select" %in% names(dots)) {
    model.select <- dots$model.select
    dots$model.select <- NULL
  } else {
    model.select <- object$.ordered_model_select
  }

  x_matrix <- ordinalgmifs_x_matrix(object, newdata)
  excluded <- intersect(
    c(
      object$.ordered_x_terms,
      object$.ordered_x_names,
      object$.ordered_x_zero
    ),
    names(newdata)
  )
  unpenalized <- newdata[, setdiff(names(newdata), excluded), drop = FALSE]

  cl <- rlang::call2(
    .fn = "predict",
    .ns = "stats",
    object = object,
    neww = object$.ordered_neww,
    newdata = unpenalized,
    newx = x_matrix,
    model.select = model.select,
    !!! dots
  )
  rlang::eval_tidy(cl)
}

match_odds_link_ordinalgmifs <- function(
  prob.model,
  reverse = FALSE,
  call = rlang::caller_env()
) {
  check_string(prob.model, arg = "probability.model", call = call)
  check_logical(reverse, arg = "reverse", call = call)

  if (prob.model == "continuation_ratio") {
    cli::cli_abort(
      c(
        paste0(
          "{.arg odds_link} cannot be {.val continuation_ratio} for the ",
          "{.val ordinalgmifs} engine."
        ),
        "i" = paste0(
          "Its native {.val ForwardCR} and {.val BackwardCR} models ",
          "correspond to stopping ratio models in other engines."
        ),
        "i" = paste0(
          "Use {.arg odds_link} = {.val stopping_ratio} with ",
          "{.arg reverse} = `FALSE` or `TRUE`."
        )
      ),
      call = call
    )
  }
  if (prob.model == "stopping_ratio") {
    if (reverse) return("BackwardCR") else return("ForwardCR")
  }
  if (reverse) {
    if (prob.model == "ForwardCR") {
      return("BackwardCR")
    } else if (prob.model == "BackwardCR") {
      return("ForwardCR")
    }
    cli::cli_abort(
      c(
        paste0(
          "{.arg reverse} can only be used with {.arg odds_link} = ",
          "{.val stopping_ratio} or native {.arg probability.model} values ",
          "{.val ForwardCR} and {.val BackwardCR}."
        ),
        "i" = "Set {.arg reverse} = `FALSE` or omit it for other odds links."
      ),
      call = call
    )
  }
  values <- c(
    cumulative_link = "Cumulative",
    adjacent_categories = "AdjCategory",
    stereotype = "Stereotype"
  )
  if (prob.model %in% names(values)) values[[prob.model]] else prob.model
}

match_ordinal_link_ordinalgmifs <- function(link, call = rlang::caller_env()) {
  check_string(link, arg = "link", call = call)
  values <- c(
    logistic = "logit",
    probit = "probit",
    cloglog = "cloglog",
    loge = "loge"
  )
  if (link %in% names(values)) values[[link]] else link
}

# resolve predictor names from `x` input
ordinalgmifs_x_names <- function(x, data, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(character())
  }
  if (is.character(x)) {
    missing <- setdiff(x, names(data))
    if (length(missing) > 0L) {
      cli::cli_abort(
        "{.arg x} names {.val {missing}} not found in {.arg data}.",
        call = call
      )
    }
    return(x)
  }
  if (is.data.frame(x) || is.matrix(x)) {
    nms <- colnames(x)
    if (is.null(nms)) {
      cli::cli_abort("{.arg x} must have column names.", call = call)
    }
    return(nms)
  }
  cli::cli_abort(
    "{.arg x} must be `NULL`, a character vector, a data frame, or a matrix.",
    call = call
  )
}

# remove predictors that are also present in the unpenalized formula
ordinalgmifs_x_remove <- function(x, terms) {
  if (is.character(x)) {
    return(setdiff(x, terms))
  }
  keep <- setdiff(colnames(x), terms)
  x[, keep, drop = FALSE]
}

# append a constant-zero penalized predictor when needed
ordinalgmifs_x_add_zero <- function(x, zero) {
  if (is.null(zero)) {
    return(x)
  }
  pad <- matrix(
    0,
    nrow = nrow(x),
    ncol = 1L,
    dimnames = list(NULL, zero)
  )
  cbind(x, pad)
}

# translate factor/character predictors into a numeric matrix
ordinalgmifs_x_translate <- function(x, data, call = rlang::caller_env()) {
  terms <- ordinalgmifs_x_names(x, data, call = call)
  if (length(terms) == 0L) {
    return(list(
      terms = terms,
      levels = list(),
      matrix = NULL
    ))
  }
  selected <- if (is.character(x)) {
    data[, terms, drop = FALSE]
  } else {
    as.data.frame(x, stringsAsFactors = FALSE)
  }
  categorical <- vapply(
    selected,
    function(column) is.factor(column) || is.character(column),
    logical(1)
  )
  levels <- lapply(selected[categorical], function(column) {
    if (is.factor(column)) levels(column) else sort(unique(column))
  })
  blocks <- vector("list", length(terms))
  column_names <- character()
  for (i in seq_along(terms)) {
    term <- terms[[i]]
    column <- selected[[term]]
    if (is.factor(column) || is.character(column)) {
      values <- as.character(column)
      if (anyNA(values)) {
        cli::cli_abort(
          "Column {.val {term}} in {.arg x} has missing values.",
          call = call
        )
      }
      lvls <- levels[[term]]
      block <- stats::model.matrix(
        ~ 0 + .x,
        data = data.frame(.x = factor(values, levels = lvls))
      )
      names_i <- paste0(term, lvls)
    } else {
      block <- as.matrix(column)
      names_i <- term
    }
    colnames(block) <- names_i
    blocks[[i]] <- block
    column_names <- c(column_names, names_i)
  }
  if (anyDuplicated(column_names)) {
    cli::cli_abort(
      "Translated {.arg x} column names must be unique.",
      call = call
    )
  }
  res <- do.call(cbind, blocks)
  rownames(res) <- NULL
  colnames(res) <- column_names
  list(
    terms = terms,
    levels = levels,
    matrix = res
  )
}

# rebuild the penalized predictor matrix from a fitted object
ordinalgmifs_x_matrix <- function(object, newdata, call = rlang::caller_env()) {
  penalized <- object$.ordered_x_names
  zero <- object$.ordered_x_zero
  if (length(penalized) == 0L && is.null(zero)) {
    return(NULL)
  }

  terms <- object$.ordered_x_terms
  if (is.null(terms)) {
    res <- as.matrix(newdata[, penalized, drop = FALSE])
    res <- ordinalgmifs_x_add_zero(res, zero)
    rownames(res) <- NULL
    return(res)
  }

  missing <- setdiff(terms, names(newdata))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg newdata} names {.val {missing}} not found.",
      call = call
    )
  }

  levels <- object$.ordered_x_levels
  if (is.null(levels)) {
    levels <- list()
  }

  # more informative errors
  selected <- newdata[, terms, drop = FALSE]
  for (term in names(levels)) {
    values <- as.character(selected[[term]])
    if (anyNA(values)) {
      cli::cli_abort(
        "Column {.val {term}} in {.arg newdata} has missing values.",
        call = call
      )
    }
    unknown <- setdiff(unique(values), levels[[term]])
    if (length(unknown) > 0L) {
      cli::cli_abort(
        paste0(
          "Column {.val {term}} in {.arg newdata} has unobserved levels ",
          "{.val {unknown}}."
        ),
        call = call
      )
    }
    selected[[term]] <- factor(values, levels = levels[[term]])
  }

  translated <- ordinalgmifs_x_translate(terms, selected, call = call)
  res <- translated$matrix[, penalized, drop = FALSE]
  res <- ordinalgmifs_x_add_zero(res, zero)
  rownames(res) <- NULL
  res
}

# derive separate formulae for fit and for prediction
ordinalgmifs_formula_split <- function(formula, data) {
  labels <- attr(stats::terms(formula, data = data), "term.labels")
  lhs <- paste(
    deparse(formula[[2L]], width.cutoff = 500L),
    collapse = " "
  )
  rhs <- if (length(labels) == 0L) "1" else paste(labels, collapse = " + ")
  env <- environment(formula)
  list(
    formula = stats::as.formula(paste(lhs, "~", rhs), env = env),
    neww = stats::as.formula(paste("~", rhs), env = env)
  )
}
