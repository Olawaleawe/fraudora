test_that("full lifecycle reproduces the reference run", {
  d <- as_fraudora_data(fraud_transactions, merchants_kyb)
  lc <- merchant_lifecycle(d)
  expect_s3_class(lc, "fraudora_lifecycle")
  expect_equal(nrow(lc$merchants), 1725)
  tb <- table(lc$merchants$action)
  expect_equal(unname(tb["BLOCK"]), 1L)
  expect_true(all(lc$merchants$composite >= 0 & lc$merchants$composite <= 100))
})

test_that("lifecycle runs on simulated data and is reproducible", {
  a <- simulate_fraudora(n_merchants = 40, n_cards = 30, n_days = 30, seed = 3)
  b <- simulate_fraudora(n_merchants = 40, n_cards = 30, n_days = 30, seed = 3)
  expect_identical(a$transactions, b$transactions)
  lc <- merchant_lifecycle(a)
  expect_equal(nrow(lc$merchants), 40)
  df <- as.data.frame(lc)
  expect_true("action" %in% names(df))
})

test_that("simulator leaves the global RNG state untouched", {
  set.seed(99); x1 <- runif(1)
  set.seed(99); invisible(simulate_fraudora(n_merchants = 10, n_cards = 5, n_days = 10, seed = 1)); x2 <- runif(1)
  expect_equal(x1, x2)
})

test_that("action playbook covers every action", {
  pb <- action_playbook()
  expect_true(all(c("STANDARD", "ENHANCED", "RESERVE", "HOLD", "BLOCK") %in% pb$action))
})
