test_that("or_forest works with mtcars and detects interactions", {

  data(mtcars)
  mtcars$am <- factor(mtcars$am)

  fit <- glm(
    am ~ wt * hp,
    data = mtcars,
    family = binomial
  )

  res <- or_forest(fit)

  # --- Basic structure ---
  expect_type(res, "list")
  expect_true(all(c("table", "plot") %in% names(res)))

  # --- Table checks ---
  tbl <- res$table
  expect_s3_class(tbl, "data.frame")

  expect_true(all(c(
    "term",
    "odds_ratio",
    "ci_low",
    "ci_high",
    "p_value",
    "term_type"
  ) %in% names(tbl)))

  # --- Intercept handling ---
  expect_false("(Intercept)" %in% tbl$term)

  # --- Interaction detection ---
  expect_true("wt:hp" %in% tbl$term)
  expect_true(any(tbl$term_type == "interaction"))

  # --- Odds ratios sanity check ---
  expect_true(all(tbl$odds_ratio > 0))

  # --- Plot creation ---
  expect_s3_class(res$plot, "ggplot")
})

