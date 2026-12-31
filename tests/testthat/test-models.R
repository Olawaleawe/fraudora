test_that("chargeback model reaches reference AUC on real data", {
  cv <- cv_chargeback_model(merchants_kyb, k = 5, seed = 1)
  expect_gt(cv$auc, 0.78)
})

test_that("transaction model and integration test run", {
  d <- small_data()
  m <- fit_transaction_model(d$transactions, method = "ridge")
  p <- predict(m, d$transactions)
  expect_length(p, nrow(d$transactions))
  expect_gt(roc_auc(p, d$transactions$is_fraud), 0.6)
  it <- integration_test(d, with = "deviation", k = 3, method = "ridge")
  expect_equal(nrow(it), 2)
  expect_s3_class(it, "fraudora_integration")
})

test_that("grouped folds keep groups together", {
  g <- rep(letters[1:10], each = 5)
  f <- grouped_folds(g, 3)
  expect_true(all(tapply(f, g, function(z) length(unique(z))) == 1))
})
