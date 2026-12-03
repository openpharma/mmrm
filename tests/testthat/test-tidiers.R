# glance ----

test_that("glance returns expected values in summary in tibble form", {
  object <- get_mmrm()
  result <- object |> glance()
  expected <- summary(object)$aic_list
  expect_tibble(result)
  expect_equal(as.list(result), expected, tolerance = 1e-4)
})

# tidy ----

test_that("tidy returns expected values in summary in tibble form", {
  object <- get_mmrm()
  result <- object |> tidy()
  expected <- summary(object)$coef
  expect_tibble(result)

  estimate_result <- as.numeric(result[[2]])
  estimate_expected <- as.numeric(expected[, 1])
  expect_equal(estimate_result, estimate_expected)
})

test_that("tidy conf.int", {
  object <- get_mmrm()
  result <- tidy(object, conf.int = TRUE)
  result <- result[, c(1, 7, 8)]
  expected <- h_tbl_confint_terms(object)
  expected <- expected[order(expected$term), ]
  expect_true(inherits(result, "tbl"))
  expect_equal(result, expected)
})

test_that("tidy conf.int level", {
  object <- get_mmrm()
  result <- tidy(object, conf.int = TRUE, conf.level = 0.9)
  result <- result[, c(1, 7, 8)]
  expected <- h_tbl_confint_terms(object, level = 0.9)
  expected <- expected[order(expected$term), ]
  expect_tibble(result)
  expect_equal(result, expected)
})

# augment ----

test_that("augment returns tibble form when called with default arguments", {
  object <- get_mmrm()
  result <- augment(object)
  expect_tibble(result)
})

test_that("augment returns prediction", {
  object <- get_mmrm()
  result <- augment(object, newdata = object$data)
  expected <- as.numeric(predict(object, newdata = object$data))
  expect_equal(result$.fitted, expected)
})

test_that("augment returns prediction with confidence interval", {
  object <- get_mmrm()
  result <- augment(object, newdata = object$data, interval = "confidence")
  result_ci <- result[, c(".fitted", ".se.fit", ".lower", ".upper")]
  expected <- tibble::as_tibble(predict(
    object,
    newdata = object$data,
    se.fit = TRUE,
    interval = "confidence"
  ))
  names(expected) <- c(".fitted", ".se.fit", ".lower", ".upper")
  expect_equal(result_ci, expected)
})

test_that("augment returns prediction with confidence interval with level", {
  object <- get_mmrm()
  result <- augment(
    object,
    newdata = object$data,
    interval = "confidence",
    level = 0.9
  )
  result_ci <- result[, c(".fitted", ".se.fit", ".lower", ".upper")]
  expected <- tibble::as_tibble(predict(
    object,
    newdata = object$data,
    se.fit = TRUE,
    interval = "confidence",
    level = 0.9
  ))
  names(expected) <- c(".fitted", ".se.fit", ".lower", ".upper")
  expect_equal(result_ci, expected)
})

test_that("augment returns prediction with prediction interval", {
  object <- get_mmrm()
  set.seed(132)
  result <- augment(
    object,
    newdata = object$data,
    interval = "prediction",
    nsim = 10L
  )
  result_pi <- result[, c(".fitted", ".se.fit", ".lower", ".upper")]
  set.seed(132)
  expected <- tibble::as_tibble(predict(
    object,
    newdata = object$data,
    se.fit = TRUE,
    interval = "prediction",
    nsim = 10L
  ))
  names(expected) <- c(".fitted", ".se.fit", ".lower", ".upper")
  expect_equal(result_pi, expected)
})

test_that("augment returns prediction with prediction interval with level", {
  object <- get_mmrm()
  set.seed(132)
  result <- augment(
    object,
    newdata = object$data,
    interval = "prediction",
    level = 0.9,
    nsim = 10L
  )
  result_pi <- result[, c(".fitted", ".se.fit", ".lower", ".upper")]
  set.seed(132)
  expected <- tibble::as_tibble(predict(
    object,
    newdata = object$data,
    se.fit = TRUE,
    interval = "prediction",
    nsim = 10L,
    level = 0.9
  ))
  names(expected) <- c(".fitted", ".se.fit", ".lower", ".upper")
  expect_equal(result_pi, expected)
})

test_that("augment returns residuals response", {
  object <- get_mmrm()
  result <- augment(object, type.residuals = "response")
  result_resid <- result$.resid
  expected <- residuals(object, type = "response")
  expect_equal(result_resid, expected)
})

test_that("augment returns residuals pearson", {
  object <- get_mmrm()
  result <- augment(object, type.residuals = "pearson")
  result_resid <- result$.resid
  expected <- residuals(object, type = "pearson")
  expect_equal(result_resid, expected)
})

test_that("augment returns residuals normalized", {
  object <- get_mmrm()
  result <- augment(object, type.residuals = "normalized")
  result_resid <- result$.resid
  expected <- residuals(object, type = "normalized")
  expect_equal(result_resid, expected)
})

test_that("augment ignores missing values in variables outside the model", {
  model_vars <- c("FEV1", "RACE", "SEX", "ARMCD", "AVISIT", "USUBJID")
  fitted_rows <- which(complete.cases(fev_data[, model_vars]))
  for (missing_rows in list(fitted_rows[1L], seq_len(nrow(fev_data)))) {
    input <- fev_data
    input$unused <- 1
    input$unused[missing_rows] <- NA_real_
    object <- mmrm(.mmrm_formula, data = input)

    for (type in c("response", "pearson", "normalized")) {
      result <- expect_silent(augment(object, type.residuals = type))
      expected_residuals <- residuals(object, type = type)
      names(expected_residuals) <- rownames(model.frame(object))

      expect_equal(result$.rownames, fitted_rows)
      expect_equal(result$FEV1, input$FEV1[fitted_rows])
      expect_equal(
        result$.fitted,
        unname(predict(object, newdata = input[fitted_rows, ]))
      )
      expect_equal(
        result$.resid,
        unname(expected_residuals[as.character(fitted_rows)])
      )
    }

    result_newdata <- expect_silent(augment(object, newdata = input))
    expect_equal(nrow(result_newdata), nrow(input))
    expect_false(".resid" %in% names(result_newdata))
  }
})

test_that("augment handles unrelated missingness when every model row is complete", {
  input <- fev_data[complete.cases(fev_data), ]
  rownames(input) <- NULL
  input$unused <- NA_real_
  object <- mmrm(.mmrm_formula, data = input)

  result <- expect_silent(augment(object))

  expect_equal(result$.rownames, seq_len(nrow(input)))
  expect_equal(result$FEV1, input$FEV1)
  expect_equal(result$.resid, input$FEV1 - result$.fitted)
})

test_that("augment aligns residuals for unsorted data and transformed terms", {
  input <- fev_data[rev(seq_len(nrow(fev_data))), ]
  rownames(input) <- NULL
  object <- mmrm(
    identity(FEV1) ~ log(FEV1_BL) + ARMCD * AVISIT + ar1(as.ordered(AVISIT) | USUBJID),
    data = input
  )
  model_vars <- c("FEV1", "FEV1_BL", "ARMCD", "AVISIT", "USUBJID")
  fitted_rows <- which(complete.cases(input[, model_vars]))

  result <- expect_silent(augment(object))

  expect_equal(result$.rownames, fitted_rows)
  expect_equal(result$FEV1_BL, input$FEV1_BL[fitted_rows])
  expect_equal(result$.fitted, unname(predict(object, newdata = input[fitted_rows, ])))
  expect_equal(result$.resid, input$FEV1[fitted_rows] - result$.fitted)
})

test_that("augment preserves input order when evaluating order-dependent terms", {
  input <- fev_data[rev(which(complete.cases(fev_data))), ]
  rownames(input) <- NULL
  object <- mmrm(
    FEV1 ~ rank(FEV1_BL, ties.method = "first") + ARMCD * AVISIT + ar1(AVISIT | USUBJID),
    data = input
  )
  expected_fitted <- fitted(object)
  names(expected_fitted) <- rownames(model.frame(object))

  result <- expect_silent(augment(object))

  expect_equal(result$.fitted, unname(expected_fitted[as.character(seq_len(nrow(input)))]))
  expect_equal(result$.resid, input$FEV1 - result$.fitted)
})

test_that("augment keeps ranks from the fitting data when responses are missing", {
  object <- mmrm(FEV1 ~ rank(FEV1_BL) + ARMCD * AVISIT + ar1(AVISIT | USUBJID), data = fev_data)
  expected_fitted <- fitted(object)
  names(expected_fitted) <- rownames(model.frame(object))

  result <- augment(object)

  expect_equal(result$.fitted, unname(expected_fitted[as.character(result$.rownames)]))
  expect_equal(result$.resid, result$FEV1 - result$.fitted)
})

test_that("augment works when a visit has no responses", {
  input <- fev_data
  input$FEV1[input$AVISIT == "VIS1"] <- NA
  object <- suppressMessages(
    mmrm(FEV1 ~ poly(FEV1_BL, 2) + ARMCD * AVISIT + ar1(AVISIT | USUBJID), data = input)
  )

  result <- augment(object)

  expect_equal(result$.resid, result$FEV1 - result$.fitted)
})

test_that("augment keeps data-dependent terms as fitted when rows are dropped", {
  terms <- c(
    "poly(FEV1_BL, 2)",
    "scale(FEV1_BL)",
    "cut(FEV1_BL, quantile(FEV1_BL, 0:4 / 4), include.lowest = TRUE)"
  )
  for (term in terms) {
    f <- as.formula(paste("FEV1 ~", term, "+ ARMCD * AVISIT + ar1(AVISIT | USUBJID)"))
    object <- mmrm(f, data = fev_data)

    result <- augment(object, interval = "confidence")

    expect_equal(result$.resid, result$FEV1 - result$.fitted, info = term)
  }
})

test_that("augment returns confidence intervals for the fitted data", {
  object <- get_mmrm()
  fitted_data <- object$data[rownames(model.frame(object)), ]
  expected <- predict(object, fitted_data, se.fit = TRUE, interval = "confidence", level = 0.9)

  result <- augment(object, interval = "confidence", level = 0.9)

  expect_equal(
    unname(as.matrix(result[c(".fitted", ".se.fit", ".lower", ".upper")])),
    unname(expected[as.character(result$.rownames), ])
  )
})

# h_tbl_confint_terms ----

test_that("h_tbl_confint_terms works as expected", {
  object <- get_mmrm()
  result <- expect_silent(h_tbl_confint_terms(object))
  expect_tibble(result, nrows = 11, ncols = 3)
  expect_names(names(result), identical.to = c("term", "conf.low", "conf.high"))
})

test_that("h_tbl_confint_terms works for model with only intercept", {
  object <- mmrm(FEV1 ~ 1 + us(AVISIT | USUBJID), data = fev_data)
  result <- expect_silent(h_tbl_confint_terms(object))
  expect_tibble(result, nrows = 1, ncols = 3)
  expect_names(names(result), identical.to = c("term", "conf.low", "conf.high"))
  expect_identical(result$term[1L], "(Intercept)")
})

# h_newdata_add_pred ----

test_that("h_newdata_add_pred works as expected when se_fit and interval requested", {
  object <- get_mmrm()
  result <- expect_silent(h_newdata_add_pred(
    x = object,
    newdata = object$data,
    se_fit = TRUE,
    interval = "confidence"
  ))
  expect_tibble(result, nrows = nrow(object$data))
  expect_names(
    names(result),
    must.include = c(".fitted", ".lower", ".upper", ".se.fit")
  )
  expect_numeric(result$.fitted, any.missing = FALSE)
  expect_numeric(result$.lower, any.missing = FALSE)
  expect_numeric(result$.upper, any.missing = FALSE)
  expect_numeric(result$.se.fit, any.missing = FALSE)
})

test_that("h_newdata_add_pred fails when se_fit requested with interval none", {
  object <- get_mmrm()
  expect_error(
    h_newdata_add_pred(
      x = object,
      newdata = object$data,
      se_fit = TRUE,
      interval = "none"
    ),
    "Must be FALSE"
  )
})

test_that("h_newdata_add_pred works as expected when interval requested but not se_fit", {
  object <- get_mmrm()
  result <- expect_silent(h_newdata_add_pred(
    x = object,
    newdata = object$data,
    se_fit = FALSE,
    interval = "confidence"
  ))
  expect_tibble(result, nrows = nrow(object$data))
  expect_names(
    names(result),
    must.include = c(".fitted", ".lower", ".upper"),
    disjunct.from = ".se.fit"
  )
})

test_that("h_newdata_add_pred works when only fit requested", {
  object <- get_mmrm()
  result <- expect_silent(h_newdata_add_pred(
    x = object,
    newdata = object$data,
    se_fit = FALSE,
    interval = "none"
  ))
  expect_tibble(result, nrows = nrow(object$data))
  expect_names(
    names(result),
    must.include = c(".fitted"),
    disjunct.from = c(".se.fit", ".lower", ".upper")
  )
})

# h_df_to_tibble ----

test_that("h_df_to_tibble works as expected", {
  df <- data.frame(a = 5, b = 3)
  result <- expect_silent(h_df_to_tibble(df))
  expected <- tibble::tibble(a = 5, b = 3)
  expect_identical(result, expected)
})

test_that("h_df_to_tibble adds a .rownames column as expected", {
  df <- data.frame(a = 5, b = 3, row.names = "first")
  result <- expect_silent(h_df_to_tibble(df))
  expected <- tibble::tibble(.rownames = "first", a = 5, b = 3)
  expect_identical(result, expected)
})

test_that("h_df_to_tibble catches errors with a useful message", {
  not_df <- get_mmrm()
  expect_error(h_df_to_tibble(not_df), "Could not coerce data to `tibble`")
})
