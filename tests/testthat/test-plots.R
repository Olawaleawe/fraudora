test_that("plots draw without error", {
  d <- small_data()
  s <- score_deviation(d$transactions)
  lc <- merchant_lifecycle(d)
  pdf(NULL); on.exit(dev.off())
  expect_silent(plot_roc(list(dev = s), d$transactions$is_fraud))
  expect_silent(plot_deviation_bands(s, d$transactions$is_fraud))
  expect_silent(plot_actions(lc))
  expect_silent(plot_drift(lc))
  expect_silent(plot(lc))
})

test_that("html report is written", {
  lc <- merchant_lifecycle(small_data())
  f <- tempfile(fileext = ".html")
  lifecycle_report(lc, f)
  expect_true(file.exists(f))
  expect_gt(file.size(f), 1000)
})
