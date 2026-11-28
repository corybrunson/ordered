#' @name ocf_parameters
#'
#' @title Dials for `ocf` engine parameters
#'
#' @description These parameters are auxiliary to random forest models that use
#'   the `ocf` engine. They correspond to tuning parameters that would be
#'   specified using `set_engine("ocf", ...)`.
#'
#' @param values A logical vector of possible values.
#' @param range A two-element vector holding the _defaults_ for the smallest and
#'   largest possible values, respectively. If a transformation is specified,
#'   these values should be in the _transformed units_.
#' @param trans A `trans` object from the `scales` package, such as
#'   `scales::transform_log10()` or `scales::transform_reciprocal()`. If not
#'   provided, the default is used which matches the units used in `range`. If
#'   no transformation, `NULL`.
#'
#' @details These functions generate parameters for [parsnip::rand_forest()]
#'   models using the `ocf` engine. See [ocf::ocf()] for more details on the
#'   original parameters. These parameters are engine-specific, not general to
#'   random forest models, so are provided here rather than in `dials`.
#'
#' The `sample_fraction()`, `honesty()`, and `honesty_fraction()` dials are
#'   shared with the `orf` engine and documented in [orf_parameters].
#'
#' * `alpha_balance()`: The split balance parameter for ordered correlation
#'   forests; tunes `alpha`, which ranges from 0 to 0.5.
#'
#' * `replace_samples()`: Whether to sample with replacement; tunes `replace`.
#'
#' The `max.depth` argument is tuned with [dials::tree_depth()].
#'
#' @returns An object of S3 parent class `param` and primary class `qual_param`
#'   or `quant_param`; see [dials::new_qual_param()] and
#'   [dials::new_quant_param()].
#'
#' @examples
#' alpha_balance()
#' replace_samples()
#'
#' @seealso [dials::trees()]
NULL

#' @rdname ocf_parameters
#' @export
alpha_balance <- function(range = c(0, 0.5), trans = NULL) {
  dials::new_quant_param(
    type = "double",
    range = range,
    inclusive = c(TRUE, TRUE),
    trans = trans,
    label = c(alpha_balance = "Balance Parameter"),
    finalize = NULL
  )
}

#' @rdname ocf_parameters
#' @export
replace_samples <- function(values = c(FALSE, TRUE)) {
  dials::new_qual_param(
    type = "logical",
    values = values,
    label = c(replace_samples = "Sample With Replacement?"),
    finalize = NULL
  )
}
