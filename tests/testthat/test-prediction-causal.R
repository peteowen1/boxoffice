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

test_that("project_daily_trajectory jointly removes weekend-bookend slope bias and clamps expansion", {
  # 10-day Fri..Sun window with exact true decay -0.06/day and strong weekend boost
  dates <- seq.Date(as.Date("2025-07-04"), by = "day", length.out = 10) # starts Friday
  dow <- weekdays(dates)
  dow_log <- ifelse(dow %in% c("Friday", "Saturday", "Sunday"), 0.8, 0.0)
  true_slope <- -0.06
  d <- data.frame(
    date = dates,
    day_number = 1:10,
    day_of_week = dow,
    daily_gross = exp(15.0 + true_slope * (1:10) + dow_log) - 1
  )
  proj <- project_daily_trajectory(d, days_ahead = 14, method = "weekday_adjusted")
  # Day 15 (Friday, day 1 + 14) should match exact true decay exp(15 + (-0.06)*15 + 0.8) - 1
  expected_d15 <- exp(15.0 + true_slope * 15 + 0.8) - 1
  actual_d15 <- proj$daily_gross[proj$day_number == 15]
  expect_equal(actual_d15, expected_d15, tolerance = 1e-4)

  # Expanding limited release (positive early slope) must never explode to trillions
  d_exp <- data.frame(
    date = dates,
    day_number = 1:10,
    day_of_week = dow,
    daily_gross = c(5e4, 6e4, 5.5e4, 2e4, 2e4, 2.2e4, 2.5e4, 8e5, 9e5, 7e5)
  )
  proj_exp <- project_daily_trajectory(d_exp, days_ahead = 120, method = "weekday_adjusted")
  expect_true(all(is.finite(proj_exp$daily_gross)))
  expect_lt(max(proj_exp$cumulative_gross), 1e9)
})

test_that("extract_all_features wires optional pre-release wiki_buzz cleanly", {
  d <- data.frame(
    day_number = 1:10,
    daily_gross = seq(1e6, 2e5, length.out = 10),
    theaters = rep(2500, 10)
  )
  wb <- data.frame(log_views_7d = 12.4, log_views_28d = 13.8, buzz_accel = 1.1, peak_day_views_28d = 95000, n_days_obs = 28L)
  ft <- boxoffice:::extract_all_features(d, n_days = 10, wiki_buzz = wb)
  expect_equal(ft$log_views_7d, 12.4)
  expect_equal(ft$buzz_accel, 1.1)
})
