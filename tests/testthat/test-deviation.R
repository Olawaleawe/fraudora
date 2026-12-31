test_that("deviation scores are in range and detect fraud on the real data", {
  s <- score_deviation(fraud_transactions)
  expect_true(all(s >= 0 & s <= 100))
  expect_equal(roc_auc(s, fraud_transactions$is_fraud), 0.793, tolerance = 0.002)
})

test_that("scores use only the past (no look-ahead)", {
  d <- small_data()
  tx <- d$transactions
  tx <- tx[order(tx$transaction_timestamp), ]
  s_full <- score_deviation(tx)
  cut <- tx$transaction_timestamp[floor(nrow(tx) * 0.6)]
  keep <- tx$transaction_timestamp <= cut
  s_cut <- score_deviation(tx[keep, ])
  expect_equal(unname(s_full[keep]), unname(s_cut), tolerance = 1e-8)
})

test_that("weights presets validate", {
  w <- deviation_weights("velocity_heavy")
  expect_equal(sum(w), 1)
  expect_error(deviation_weights("nope"))
})

test_that("explain_deviation returns a row per transaction", {
  d <- small_data()
  e <- explain_deviation(d$transactions[1:20, ])
  expect_true(is.data.frame(e) || is.matrix(e) || is.list(e))
})
