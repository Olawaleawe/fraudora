test_that("roc_auc is correct on known cases", {
  expect_equal(roc_auc(c(.1, .2, .8, .9), c(0, 0, 1, 1)), 1)
  expect_equal(roc_auc(c(.9, .8, .2, .1), c(0, 0, 1, 1)), 0)
  expect_equal(roc_auc(c(.5, .5, .5, .5), c(0, 1, 0, 1)), 0.5)
  # agrees with the Mann-Whitney definition, ties included
  set.seed(1)
  s <- round(runif(200), 1); y <- rbinom(200, 1, .3)
  p <- s[y == 1]; n <- s[y == 0]
  mw <- mean(outer(p, n, function(a, b) (a > b) + 0.5 * (a == b)))
  expect_equal(roc_auc(s, y), mw)
})

test_that("threshold_table and score_bands are consistent", {
  d <- small_data()
  s <- score_deviation(d$transactions)
  tt <- threshold_table(s, d$transactions$is_fraud, c(20, 30))
  expect_equal(nrow(tt), 2)
  b <- score_bands(s, d$transactions$is_fraud)
  expect_equal(sum(b$n), nrow(d$transactions))
})
