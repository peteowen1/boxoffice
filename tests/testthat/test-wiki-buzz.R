test_that("compute_pre_release_wiki_buzz is strictly causal and detects pre-release acceleration", {
  rel <- as.Date("2024-03-01")
  # 21 earlier days at 1,000/day, final 7 days surging to 10,000/day, release day 999,999 MUST NOT leak!
  dates <- seq(rel - 28L, rel + 2L, by = "day")
  views <- ifelse(dates >= rel, 999999, ifelse(dates >= rel - 7L, 10000, 1000))
  df <- data.frame(date = dates, views = views)

  bz <- compute_pre_release_wiki_buzz(df, asof_date = rel)
  expect_equal(bz$views_7d, 70000)
  expect_equal(bz$views_28d, 70000 + 21000)
  expect_equal(bz$peak_day_views_28d, 10000) # 999,999 on release day excluded!
  expect_gt(bz$buzz_accel, 2.0) # strong surge into release week
  expect_equal(bz$n_days_obs, 28L)
})
