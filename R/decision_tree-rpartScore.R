#' @name rpartScore_wrapper
#'
#' @title Fit wrapper for `rpartScore`
#'
#' @description Fit [`rpartScore`][rpartScore::rpartScore] models from
#'   parsnip-standard arguments.
#'
#' @param formula The formula to pass.
#' @param data The data frame to pass.
#' @param ... Additional arguments to pass.
#'
#' @details The wrapper converts an ordered or factor response in `data` to
#'   integer before calling [rpartScore::rpartScore()], which requires a
#'   numeric response.
#'
#' @returns An object of S3 class `rpart` as returned by
#'   [rpartScore::rpartScore()].
#'
#' @examplesIf rlang::is_installed("MASS") && rlang::is_installed("rpartScore")
#' house_data <-
#'   MASS::housing[rep(seq(nrow(MASS::housing)), MASS::housing$Freq), -5]
#' # subsample to reduce runtime
#' house_data <- house_data[sample(nrow(house_data), nrow(house_data) / 5), ]
#' # fit wrapper
#' ( fit_orig <- rpartScore::rpartScore(
#'   formula = Sat ~ Infl + Type + Cont,
#'   data = transform(house_data, Sat = as.integer(Sat))
#' ) )
#' ( fit_wrap <- rpartScore_wrapper(
#'   formula = Sat ~ Infl + Type + Cont,
#'   data = house_data
#' ) )
#'
#' @keywords internal
NULL

#' @rdname rpartScore_wrapper
#' @export
rpartScore_wrapper <- function(formula, data, ...) {
  rlang::check_installed("rpartScore")
  # convert response variable in `data` from ordinal to integer
  lhs <- rlang::f_lhs(formula)
  data[[lhs]] <- as.integer(data[[lhs]])
  # execute call on modified inputs
  cl <- rlang::call2(
    .fn = "rpartScore",
    .ns = "rpartScore",
    formula = rlang::expr(formula),
    data = rlang::expr(data),
    ...
  )
  rlang::eval_tidy(cl)
}
