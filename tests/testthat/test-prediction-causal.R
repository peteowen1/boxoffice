test_that("extract_theater_features strictly restricts to day_number <= n_days (zero future leakage)", {
  d <- data.frame(
    day_number = 1:30,
    daily_gross = seq(1e6, 1e5, length.out = 30),
    theaters = c(rep(100, 10), rep(3500, 20)),
    per_theater_avg = c(rep(10000, 10), rep(500, 20))
  )
  ft10 <- boxoffice:::extract_theater_features(d, n_days = 10)
  expect_equal(ft10$opening_theaters, 100)
  expect_equal(ft10$max_theaters, 100)
  expect_equal(ft10$theaters_expanded, 0L)

  # Mutating theaters after day 10 must have ZERO effect on extract_all_features(n_days = 10)
  d_mut <- d
  d_mut$theaters[11:30] <- 9999
  a1 <- boxoffice:::extract_all_features(d, n_days = 10)
  a2 <- boxoffice:::extract_all_features(d_mut, n_days = 10)
  expect_equal(a1$max_theaters, a2$max_theaters)
  expect_equal(a1$theaters_expanded, a2$theaters_expanded)
})

test_that("project_total_gross scales multiplier confidence intervals to dollar units", {
  skip_if_not_installed("xgboost")
  set.seed(42)
  n <- 120
  fm <- data.frame(
    year = rep(2015:2024, each = 12),
    weekend1_gross = exp(rnorm(n, log(1e7), 0.7)),
    day1_gross = exp(rnorm(n, log(4e6), 0.7)),
    opening_theaters = sample(500:3500, n, replace = TRUE)
  )
  fm$total_gross <- fm$weekend1_gross * pmax(1.5, 2.8 + rnorm(n, 0, 0.4))

  m_mult <- train_projection_model(fm, target = "multiplier", n_days = 10, cv_folds = 3, verbose = FALSE)
  pr <- project_total_gross(m_mult, fm[1, , drop = FALSE], confidence_level = 0.95)
  # CI width in dollars must be substantial (> 10% of predicted_total), NOT ~2*0.4 dollars!
  expect_gt(pr$upper_bound - pr$lower_bound, 0.1 * pr$predicted_total)
  expect_lt(pr$lower_bound, pr$predicted_total)
  expect_gt(pr$upper_bound, pr$predicted_total)
})
