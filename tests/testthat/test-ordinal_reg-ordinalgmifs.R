# model: basic -----------------------------------------------------------------

test_that("model object", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()

  orig_fit <- ordinalgmifs::ordinalgmifs(
    y ~ z,
    data = ex$data,
    x = ex$x
  )

  tidy_spec <- ordinal_reg() |>
    set_engine("ordinalgmifs", x = c("x1", "x2", "x3")) |>
    set_mode("classification")
  tidy_fit <- fit(tidy_spec, y ~ z, data = ex$data)

  tidy_fit$fit$.ordered_x_names <- NULL
  tidy_fit$fit$.ordered_x_terms <- NULL
  tidy_fit$fit$.ordered_x_levels <- NULL
  tidy_fit$fit$.ordered_x_zero <- NULL
  tidy_fit$fit$.ordered_neww <- NULL
  tidy_fit$fit$.ordered_model_select <- NULL
  expect_equal(orig_fit, tidy_fit$fit)
})

# prediction: class ------------------------------------------------------------

test_that("class prediction", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()

  tidy_spec <- ordinal_reg() |>
    set_engine("ordinalgmifs", x = c("x1", "x2", "x3")) |>
    set_mode("classification")
  tidy_fit <- fit(tidy_spec, y ~ z, data = ex$data)

  orig_pred <- predict(
    tidy_fit$fit,
    neww = ~z,
    newdata = ex$data,
    newx = ex$x
  )
  orig_pred <- factor(orig_pred$class, levels = levels(ex$data$y))
  orig_pred <- tibble::tibble(.pred_class = orig_pred)
  tidy_pred <- predict(tidy_fit, ex$data)
  expect_equal(tidy_pred, orig_pred)
})

# prediction: probability ------------------------------------------------------

test_that("probability prediction", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()

  tidy_spec <- ordinal_reg(odds_link = "stereotype") |>
    set_engine("ordinalgmifs", x = c("x1", "x2")) |>
    set_mode("classification")
  tidy_fit <- fit(tidy_spec, y ~ z, data = ex$data)

  orig_pred <- predict(
    tidy_fit$fit,
    neww = ~z,
    newdata = ex$data,
    newx = ex$x[, seq(2)]
  )
  orig_pred <- orig_pred$predicted
  colnames(orig_pred) <- levels(ex$data$y)
  orig_pred <- tibble::as_tibble(orig_pred)
  orig_pred <- set_names(orig_pred, paste0(".pred_", levels(ex$data$y)))
  tidy_pred <- predict(tidy_fit, ex$data, type = "prob")
  expect_equal(tidy_pred, orig_pred)
})

# argument handling ------------------------------------------------------------

test_that("link values are matched to native values", {
  expect_equal(
    unname(vapply(
      c(
        "cumulative_link",
        "adjacent_categories",
        "stopping_ratio",
        "stereotype"
      ),
      match_odds_link_ordinalgmifs,
      character(1)
    )),
    c("Cumulative", "AdjCategory", "ForwardCR", "Stereotype")
  )

  expect_equal(
    unname(vapply(
      c("stopping_ratio", "ForwardCR", "BackwardCR"),
      \(x) match_odds_link_ordinalgmifs(x, reverse = TRUE),
      character(1)
    )),
    c("BackwardCR", "BackwardCR", "ForwardCR")
  )

  expect_equal(
    unname(vapply(
      c("logistic", "probit", "cloglog", "loge"),
      match_ordinal_link_ordinalgmifs,
      character(1)
    )),
    c("logit", "probit", "cloglog", "loge")
  )

  expect_equal(match_odds_link_ordinalgmifs("AdjCategory"), "AdjCategory")
  expect_equal(match_ordinal_link_ordinalgmifs("logit"), "logit")
})

test_that("unsupported odds links and reverse combinations error", {
  expect_snapshot(
    match_odds_link_ordinalgmifs("continuation_ratio"),
    error = TRUE
  )
  expect_snapshot(
    match_odds_link_ordinalgmifs("continuation_ratio", reverse = TRUE),
    error = TRUE
  )
  expect_snapshot(
    match_odds_link_ordinalgmifs("cumulative_link", reverse = TRUE),
    error = TRUE
  )
  expect_snapshot(
    match_odds_link_ordinalgmifs("Stereotype", reverse = TRUE),
    error = TRUE
  )
  expect_snapshot(
    match_odds_link_ordinalgmifs("stopping_ratio", reverse = NA),
    error = TRUE
  )
})

test_that("stopping ratio direction is translated", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()
  link <- "cloglog"
  strip <- function(x) {
    x$.ordered_x_names <- NULL
    x$.ordered_x_terms <- NULL
    x$.ordered_x_levels <- NULL
    x$.ordered_x_zero <- NULL
    x$.ordered_neww <- NULL
    x$.ordered_model_select <- NULL
    x
  }

  forward <- ordinal_reg(
    ordinal_link = link,
    odds_link = "stopping_ratio"
  ) |>
    set_engine("ordinalgmifs", x = c("x1", "x2")) |>
    set_mode("classification") |>
    fit(y ~ z, data = ex$data)
  expect_equal(
    strip(forward$fit),
    ordinalgmifs::ordinalgmifs(
      y ~ z,
      data = ex$data,
      x = ex$x[, seq(2)],
      probability.model = "ForwardCR",
      link = link
    )
  )

  backward <- ordinal_reg(
    ordinal_link = link,
    odds_link = "stopping_ratio"
  ) |>
    set_engine("ordinalgmifs", x = c("x1", "x2"), reverse = TRUE) |>
    set_mode("classification") |>
    fit(y ~ z, data = ex$data)
  expect_equal(
    strip(backward$fit),
    ordinalgmifs::ordinalgmifs(
      y ~ z,
      data = ex$data,
      x = ex$x[, seq(2)],
      probability.model = "BackwardCR",
      link = link
    )
  )

  flipped <- ordinalgmifs_wrapper(
    y ~ z,
    ex$data,
    x = c("x1", "x2"),
    probability.model = "ForwardCR",
    link = link,
    reverse = TRUE
  )
  expect_equal(
    strip(flipped),
    ordinalgmifs::ordinalgmifs(
      y ~ z,
      data = ex$data,
      x = ex$x[, seq(2)],
      probability.model = "BackwardCR",
      link = link
    )
  )
})

test_that("penalized predictors are resolved", {
  ex <- get_ordinalgmifs_ex()

  expect_equal(ordinalgmifs_x_names(NULL, ex$data), character())
  expect_equal(ordinalgmifs_x_names(c("x2", "z"), ex$data), c("x2", "z"))
  expect_equal(
    ordinalgmifs_x_names(ex$data[, c("x1", "x2")], ex$data),
    c("x1", "x2")
  )
  expect_error(
    ordinalgmifs_x_names("nope", ex$data),
    "not found"
  )
})

test_that("factor and character penalized predictors are translated", {
  skip_if_not_installed("ordinalgmifs")

  set.seed(seed)
  d <- data.frame(
    y = factor(
      rep(c("low", "mid", "high"), each = 12),
      levels = c("low", "mid", "high")
    ),
    f = factor(rep(c("a", "b", "c", "d"), each = 9, length.out = 36)),
    ch = rep(c("u", "v", "w"), times = 12),
    z = rnorm(36),
    w = rnorm(36),
    stringsAsFactors = FALSE
  )

  wrap_fit <- ordinalgmifs_wrapper(
    y ~ z,
    d,
    x = c("f", "ch"),
    epsilon = 0.1
  )

  expect_equal(
    colnames(wrap_fit$x),
    c("fa", "fb", "fc", "fd", "chu", "chv", "chw")
  )
  expect_equal(wrap_fit$.ordered_x_names, colnames(wrap_fit$x))
  expect_equal(colnames(wrap_fit$w), "z")
  expect_equal(
    predict_ordinalgmifs_wrapper(wrap_fit, d),
    predict(wrap_fit, neww = ~z, newdata = d, newx = wrap_fit$x)
  )

  spec <- ordinal_reg() |>
    set_engine("ordinalgmifs", x = c("f", "ch"), epsilon = 0.1) |>
    set_mode("classification")
  tidy_fit <- fit(spec, y ~ z, data = d)
  expect_equal(nrow(predict(tidy_fit, d, type = "prob")), nrow(d))

  d0 <- d
  d0$ch[[1L]] <- "unknown"
  expect_error(predict_ordinalgmifs_wrapper(wrap_fit, d0), "unobserved levels")
  d0$ch[[1L]] <- NA_character_
  expect_error(predict_ordinalgmifs_wrapper(wrap_fit, d0), "missing values")
})

test_that("overlapping and single penalized predictors are handled", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()
  strip <- function(x) {
    x$.ordered_x_names <- NULL
    x$.ordered_x_terms <- NULL
    x$.ordered_x_levels <- NULL
    x$.ordered_x_zero <- NULL
    x$.ordered_neww <- NULL
    x$.ordered_model_select <- NULL
    x
  }

  non_olap_fit <- ordinalgmifs::ordinalgmifs(
    y ~ x1 + z,
    ex$data,
    x = c("x2", "x3"),
    epsilon = 0.1
  )
  expect_warning(
    olap_fit <- ordinalgmifs_wrapper(
      y ~ x1 + z,
      ex$data,
      x = c("x1", "x2", "x3"),
      epsilon = 0.1
    ),
    "removed"
  )
  expect_equal(ncol(olap_fit$x), 2L)
  expect_equal(
    predict_ordinalgmifs_wrapper(olap_fit, ex$data),
    predict(non_olap_fit)
  )
  expect_no_error(
    de_olap_fit <- ordinalgmifs::ordinalgmifs(
      y ~ x1 + z,
      data = ex$data,
      x = cbind(x2 = ex$x[, "x2"], x3 = ex$x[, "x3"]),
      epsilon = 0.1
    )
  )
  expect_equal(
    strip(olap_fit),
    de_olap_fit
  )
  expect_equal(
    predict_ordinalgmifs_wrapper(olap_fit, ex$data),
    predict(de_olap_fit)
  )

  expect_error(
    ordinalgmifs::ordinalgmifs(
      y ~ z,
      ex$data,
      x = "x1",
      epsilon = 0.1
    ),
    "non-conformable"
  )
  expect_no_error(
    sing_fit <- ordinalgmifs_wrapper(
      y ~ z,
      ex$data,
      x = "x1",
      epsilon = 0.1
    )
  )
  expect_equal(ncol(sing_fit$x), 2L)
  expect_no_error(
    de_sing_fit <- ordinalgmifs::ordinalgmifs(
      y ~ z,
      data = ex$data,
      x = cbind(x1 = ex$x[, "x1"], .zero = 0),
      epsilon = 0.1
    )
  )
  expect_equal(
    strip(sing_fit),
    de_sing_fit
  )
  expect_equal(
    predict_ordinalgmifs_wrapper(sing_fit, ex$data),
    predict(de_sing_fit)
  )

  d <- ex$data
  d$.zero <- 0
  expect_no_error(
    coll_fit <- ordinalgmifs_wrapper(
      y ~ z,
      d,
      x = "x1",
      epsilon = 0.1
    )
  )
  expect_equal(colnames(coll_fit$x), c("x1", ".zero.1"))
  expect_equal(
    predict_ordinalgmifs_wrapper(coll_fit, d),
    predict(coll_fit)
  )
})

# translation & interfaces -----------------------------------------------------

test_that("interfaces agree", {
  skip_if_not_installed("ordinalgmifs")
  ex <- get_ordinalgmifs_ex()

  spec <- ordinal_reg() |>
    set_engine("ordinalgmifs", x = c("x1", "x2")) |>
    set_mode("classification")

  expect_snapshot({
    f_fit <- fit(spec, y ~ ., data = ex$data)
    xy_fit <- fit_xy(spec, x = ex$data[, -1], y = ex$data$y)
  })

  expect_equal(
    predict(f_fit, ex$data, type = "prob"),
    predict(xy_fit, ex$data, type = "prob")
  )
})

test_that("translation", {
  spec <- ordinal_reg(
    ordinal_link = "logistic",
    odds_link = "stereotype"
  ) |>
    set_engine("ordinalgmifs", x = c("x1", "x2")) |>
    set_mode("classification")
  expect_snapshot(spec |> translate())

  reverse_spec <- ordinal_reg(
    ordinal_link = "cloglog",
    odds_link = "stopping_ratio"
  ) |>
    set_engine("ordinalgmifs", x = c("x1", "x2"), reverse = TRUE) |>
    set_mode("classification")
  expect_snapshot(reverse_spec |> translate())
})
