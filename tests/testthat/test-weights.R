test_that("autoReg.glm and fit2model work with sample weights in calling environment", {
  data(cancer, package = "survival")
  set.seed(123)
  w <- runif(nrow(colon), 0.5, 2)
  fit <- suppressWarnings(
    glm(status ~ rx + sex + age + obstruct + nodes, weights = w, data = colon, family = "binomial")
  )
  fit_unw <- glm(status ~ rx + sex + age + obstruct + nodes, data = colon, family = "binomial")

  model_df <- fit2model(fit)
  expect_s3_class(model_df, "data.frame")
  expect_equal(nrow(model_df), nrow(colon))

  res <- suppressWarnings(autoReg(fit))
  expect_s3_class(res, "autoReg")

  expected_multi <- fit2summary(fit)
  matched <- merge(res[, c("id", "OR (multivariable)")], expected_multi, by = "id")
  expect_gt(nrow(matched), 0)
  expect_equal(matched[["OR (multivariable)"]], matched[["stats"]])

  res_full <- suppressWarnings(autoReg(fit, uni = TRUE, final = TRUE))
  res_unw_full <- autoReg(fit_unw, uni = TRUE, final = TRUE)
  expect_s3_class(res_full, "autoReg")
  expect_true(all(c("OR (univariable)", "OR (multivariable)", "OR (final)") %in% names(res_full)))

  uni_expected <- do.call(rbind, lapply(c("rx", "sex", "age", "obstruct", "nodes"), function(v) {
    m <- suppressWarnings(glm(as.formula(paste("status ~", v)), weights = w, data = colon, family = "binomial"))
    s <- fit2summary(m)
    s[s$id != "(Intercept)", , drop = FALSE]
  }))
  matched_uni <- merge(res_full[, c("id", "OR (univariable)")], uni_expected, by = "id")
  expect_equal(nrow(matched_uni), nrow(uni_expected))
  expect_equal(matched_uni[["OR (univariable)"]], matched_uni[["stats"]])

  sig_vars <- c("rx", "sex", "age", "obstruct", "nodes")[vapply(
    c("rx", "sex", "age", "obstruct", "nodes"),
    function(v) {
      m <- suppressWarnings(glm(as.formula(paste("status ~", v)), weights = w, data = colon, family = "binomial"))
      any(summary(m)$coeff[-1, 4] < 0.2)
    },
    logical(1)
  )]
  mf <- fit$model
  step_fit <- suppressWarnings(step(
    glm(as.formula(paste("status ~", paste(sig_vars, collapse = "+"))),
        weights = `(weights)`, data = mf, family = "binomial"),
    trace = 0
  ))
  final_vars <- attr(step_fit$terms, "term.labels")
  final_refit <- suppressWarnings(
    glm(as.formula(paste("status ~", paste(final_vars, collapse = "+"))),
        weights = w, data = colon, family = "binomial")
  )
  matched_final <- merge(res_full[, c("id", "OR (final)")], fit2summary(final_refit), by = "id")
  expect_gt(nrow(matched_final), 0)
  expect_equal(matched_final[["OR (final)"]], matched_final[["stats"]])

  expect_false(identical(res_full[["OR (univariable)"]], res_unw_full[["OR (univariable)"]]))
  expect_false(identical(res_full[["OR (multivariable)"]], res_unw_full[["OR (multivariable)"]]))
  expect_false(identical(res_full[["OR (final)"]], res_unw_full[["OR (final)"]]))
})

test_that("autoReg.glm preserves sample weights from data column regardless of argument order", {
  data(cancer, package = "survival")
  set.seed(123)
  colon_w <- colon
  colon_w$w <- runif(nrow(colon_w), 0.5, 2)

  fit_env <- suppressWarnings(
    glm(status ~ rx + sex + age + obstruct + nodes, weights = colon_w$w, data = colon, family = "binomial")
  )
  fit_col <- suppressWarnings(
    glm(status ~ rx + sex + age + obstruct + nodes, data = colon_w, weights = w, family = "binomial")
  )

  res_env <- suppressWarnings(autoReg(fit_env, uni = TRUE, final = TRUE))
  res_col <- suppressWarnings(autoReg(fit_col, uni = TRUE, final = TRUE))
  expect_identical(res_col, res_env)
})

test_that("fit2list preserves weights, forwards ... cleanly, and keeps calls compact", {
  data(cancer, package = "survival")
  set.seed(42)
  colon_w <- colon
  colon_w$w <- runif(nrow(colon_w), 0.5, 2)
  w_env <- runif(nrow(colon_w), 0.2, 3)

  fit <- suppressWarnings(
    glm(status ~ rx + age, weights = w, data = colon_w, family = "binomial")
  )
  fl <- suppressWarnings(fit2list(fit))
  expect_s3_class(fl, "fitlist")
  expect_length(fl, 2)

  expected_uni <- suppressWarnings(
    glm(status ~ rx, weights = w, data = colon_w, family = "binomial")
  )
  expect_equal(coef(fl[[1]]), coef(expected_uni))
  expect_equal(unname(fl[[1]]$prior.weights), colon_w$w)

  fl_unweighted <- fit2list(fit, weights = NULL)
  expected_unweighted <- glm(status ~ rx, data = colon_w, family = "binomial")
  expect_equal(coef(fl_unweighted[[1]]), coef(expected_unweighted))

  fit_base <- glm(status ~ rx + nodes, data = colon, family = "binomial")
  fl_env <- suppressWarnings(fit2list(fit_base, weights = w_env))
  expected_env <- suppressWarnings(
    glm(status ~ rx, weights = w_env, data = colon, family = "binomial")
  )
  expect_equal(coef(fl_env[[1]]), coef(expected_env))
  call_str <- paste(deparse(fl_env[[1]]$call), collapse = "")
  expect_true(grepl("weights = w_env", call_str, fixed = TRUE))
  expect_lt(nchar(call_str), 200)

  fl_na <- fit2list(fit_base, na.action = na.exclude)
  expect_s3_class(fl_na[[2]]$na.action, "exclude")
  na_call_str <- paste(deparse(fl_na[[2]]$call), collapse = "")
  expect_true(grepl("na.action = na.exclude", na_call_str, fixed = TRUE))
  expect_lt(nchar(na_call_str), 200)
})

test_that("autoReg.lm works with sample weights across uni, multi, and final", {
  fit_lm <- lm(mpg ~ wt * hp + am + I(wt^2), weights = wt, data = mtcars)
  fit_lm_unw <- lm(mpg ~ wt * hp + am + I(wt^2), data = mtcars)

  res_lm <- autoReg(fit_lm, uni = TRUE, final = TRUE)
  res_lm_unw <- autoReg(fit_lm_unw, uni = TRUE, final = TRUE)
  expect_s3_class(res_lm, "autoReg")

  uni_terms <- attr(fit_lm$terms, "term.labels")
  uni_expected <- do.call(rbind, lapply(uni_terms, function(v) {
    m <- lm(as.formula(paste("mpg ~", v)), weights = wt, data = mtcars)
    s <- fit2summary(m)
    s[s$id != "(Intercept)", , drop = FALSE]
  }))
  matched_uni <- merge(res_lm[, c("id", "Coefficient (univariable)")], uni_expected, by = "id")
  expect_equal(nrow(matched_uni), nrow(uni_expected))
  expect_equal(matched_uni[["Coefficient (univariable)"]], matched_uni[["stats"]])

  matched_multi <- merge(res_lm[, c("id", "Coefficient (multivariable)")], fit2summary(fit_lm), by = "id")
  expect_gt(nrow(matched_multi), 0)
  expect_equal(matched_multi[["Coefficient (multivariable)"]], matched_multi[["stats"]])

  step_lm <- step(fit_lm, trace = 0)
  matched_final <- merge(res_lm[, c("id", "Coefficient (final)")], fit2summary(step_lm), by = "id")
  expect_gt(nrow(matched_final), 0)
  expect_equal(matched_final[["Coefficient (final)"]], matched_final[["stats"]])

  expect_false(identical(res_lm[["Coefficient (univariable)"]], res_lm_unw[["Coefficient (univariable)"]]))
  expect_false(identical(res_lm[["Coefficient (multivariable)"]], res_lm_unw[["Coefficient (multivariable)"]]))
  expect_false(identical(res_lm[["Coefficient (final)"]], res_lm_unw[["Coefficient (final)"]]))
})

test_that("autoReg.glm and fit2list handle weighted comparison LHS and no-data models including NAs", {
  data(cancer, package = "survival")
  set.seed(99)
  colon_w <- colon
  colon_w$w <- runif(nrow(colon_w), 0.5, 2)

  fit_eq <- suppressWarnings(
    glm(status == 1 ~ rx + age + nodes, weights = w, data = colon_w, family = "binomial")
  )
  res_eq <- suppressWarnings(autoReg(fit_eq, uni = TRUE, threshold = 1))
  expect_s3_class(res_eq, "autoReg")

  matched_eq_multi <- merge(res_eq[, c("id", "OR (multivariable)")], fit2summary(fit_eq), by = "id")
  expect_gt(nrow(matched_eq_multi), 0)
  expect_equal(matched_eq_multi[["OR (multivariable)"]], matched_eq_multi[["stats"]])

  colon_eq <- colon_w[rownames(fit_eq$model), ]
  eq_uni_expected <- do.call(rbind, lapply(c("rx", "age", "nodes"), function(v) {
    m <- suppressWarnings(glm(as.formula(paste("status == 1 ~", v)), weights = w, data = colon_eq, family = "binomial"))
    s <- fit2summary(m)
    s[s$id != "(Intercept)", , drop = FALSE]
  }))
  matched_eq_uni <- merge(res_eq[, c("id", "OR (univariable)")], eq_uni_expected, by = "id")
  expect_equal(nrow(matched_eq_uni), nrow(eq_uni_expected))
  expect_equal(matched_eq_uni[["OR (univariable)"]], matched_eq_uni[["stats"]])

  fit_eq_unw <- glm(status == 1 ~ rx + age + nodes, data = colon_w, family = "binomial")
  res_eq_unw <- autoReg(fit_eq_unw, uni = TRUE, threshold = 1)
  expect_false(identical(res_eq[["OR (univariable)"]], res_eq_unw[["OR (univariable)"]]))
  expect_false(identical(res_eq[["OR (multivariable)"]], res_eq_unw[["OR (multivariable)"]]))

  set.seed(99)
  n <- 40
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  y <- rbinom(n, 1, stats::plogis(1.5 * x1 - 1.2 * x2))
  w_vec <- runif(n, 0.5, 2)
  fit_nodata <- suppressWarnings(glm(y ~ x1 + x2, weights = w_vec, family = "binomial"))
  res_nodata <- suppressWarnings(autoReg(fit_nodata, uni = TRUE, threshold = 1))
  expect_s3_class(res_nodata, "autoReg")

  matched_nd_multi <- merge(res_nodata[, c("id", "OR (multivariable)")], fit2summary(fit_nodata), by = "id")
  expect_equal(matched_nd_multi[["OR (multivariable)"]], matched_nd_multi[["stats"]])

  nd_uni_expected <- do.call(rbind, lapply(c("x1", "x2"), function(v) {
    m <- suppressWarnings(glm(as.formula(paste("y ~", v)), weights = w_vec, family = "binomial"))
    s <- fit2summary(m)
    s[s$id != "(Intercept)", , drop = FALSE]
  }))
  matched_nd_uni <- merge(res_nodata[, c("id", "OR (univariable)")], nd_uni_expected, by = "id")
  expect_equal(matched_nd_uni[["OR (univariable)"]], matched_nd_uni[["stats"]])

  y_na <- y
  y_na[3] <- NA
  w2 <- runif(n, 0.5, 2)
  fit_glm_na <- suppressWarnings(glm(y_na ~ x1 + x2, family = "binomial"))
  fl_glm_na <- suppressWarnings(fit2list(fit_glm_na, weights = w2))
  expected_glm_na <- suppressWarnings(glm(y_na ~ x1, weights = w2, subset = !is.na(y_na), family = "binomial"))
  expect_equal(coef(fl_glm_na[[1]]), coef(expected_glm_na))
  expect_lt(nchar(paste(deparse(fl_glm_na[[1]]$call), collapse = "")), 200)

  y_num_na <- 1.5 * x1 - 0.8 * x2 + rnorm(n, sd = 0.2)
  y_num_na[5] <- NA
  fit_lm_na <- lm(y_num_na ~ x1 + x2)
  fl_lm_na <- fit2list(fit_lm_na, weights = w2)
  expected_lm_na <- lm(y_num_na ~ x1, weights = w2, subset = !is.na(y_num_na))
  expect_equal(coef(fl_lm_na[[1]]), coef(expected_lm_na))

  expect_error(
    fit2list(fit_glm_na, weights = c(1, 2, 3)),
    "complete-case model frame rows"
  )
})
