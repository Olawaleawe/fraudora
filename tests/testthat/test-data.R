test_that("bundled datasets have the documented shape", {
  expect_equal(nrow(fraud_transactions), 60000)
  expect_equal(nrow(merchants_kyb), 1725)
  expect_true(all(c("card_id", "merchant_id", "is_fraud") %in% names(fraud_transactions)))
  expect_equal(mean(fraud_transactions$is_fraud), 0.04466667, tolerance = 1e-6)
})

test_that("as_fraudora_data validates and prints", {
  d <- small_data()
  expect_s3_class(d, "fraudora_data")
  expect_output(print(d), "fraudora_data")
  expect_error(as_fraudora_data(fraud_transactions[, 1:3], merchants_kyb))
})
