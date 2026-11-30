#' @name ordinalgmifs_parameters
#'
#' @title Dials for `ordinalgmifs` engine parameters
#'
#' @description These parameters are auxiliary to ordinal regression models that
#'   use the `ordinalgmifs` engine. They correspond to tuning parameters that
#'   would be specified using `set_engine("ordinalgmifs", ...)`.
#'
#' @details The vectors `values_odds_link_ordinalgmifs` and
#'   `values_ordinal_link_ordinalgmifs` extend and restrict the `odds_link` and
#'   `ordinal_link` dials for [parsnip::ordinal_reg()] models using the
#'   `ordinalgmifs` engine.
#'
#' @returns An object of S3 parent class `param` and primary class `qual_param`;
#'   see [dials::new_qual_param()].
#'
#' @examples
#' values_odds_link_ordinalgmifs
#' dials::odds_link(values = values_odds_link_ordinalgmifs)
#' values_ordinal_link_ordinalgmifs
#' dials::ordinal_link(values = values_ordinal_link_ordinalgmifs)
#'
#' @seealso [dials::odds_link()], [dials::ordinal_link()], and
#'   [ordinalgmifs::ordinalgmifs()].
#'
#' @keywords internal
NULL

#' @rdname ordinalgmifs_parameters
#' @export
values_odds_link_ordinalgmifs <- c(
  setdiff(dials::values_odds_link, "continuation_ratio"),
  "stereotype"
)

#' @rdname ordinalgmifs_parameters
#' @export
values_ordinal_link_ordinalgmifs <- c(
  "logistic",
  "probit",
  "cloglog",
  "loge"
)
