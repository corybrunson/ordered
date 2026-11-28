#' @name rpartScore_parameters
#'
#' @title Dials for `rpartScore` engine parameters
#'
#' @description These parameters are auxiliary to decision tree models that use
#'   the `rpartScore` engine. They correspond to tuning parameters that would be
#'   specified using `set_engine("rpartScore", ...)`.
#'
#' @param values A character string of possible values.
#'
#' @details `split_func` and `prune_func` are dials for `split` and `prune`,
#'   respectively. See [rpartScore::rpartScore()] for more details on the
#'   original parameters. These parameters are engine-specific, not general to
#'   decision tree models, so are provided here rather than in `dials`.
#'
#' @returns An object of S3 parent class `param` and primary class `qual_param`;
#'   see [dials::new_qual_param()].
#'
#' @examples
#' split_func()
#' prune_func()
#'
#' @seealso [dials::trees()]
NULL

#' @rdname rpartScore_parameters
#' @export
split_func <- function(values = c("abs", "quad")) {
  dials::new_qual_param(
    type = "character",
    values = values,
    label = c(split_func = "Splitting Function"),
    finalize = NULL
  )
}

#' @rdname rpartScore_parameters
#' @export
prune_func <- function(values = c("mr", "mc")) {
  dials::new_qual_param(
    type = "character",
    values = values,
    label = c(prune_func = "Pruning Function"),
    finalize = NULL
  )
}
