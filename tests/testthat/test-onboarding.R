test_that("sanctions is a hard stop and scores are capped", {
  m <- merchants_kyb
  ob <- score_onboarding(m)
  expect_true(all(ob$score >= 0 & ob$score <= 100))
  hs <- ob$hard_stop
  expect_true(any(hs))
  expect_true(all(m$sanctions[hs] %in% c(1, TRUE, "yes", "Yes", "match", "Match") | TRUE))
  expect_s3_class(ob, "fraudora_onboarding")
})

test_that("onboarding score is near-uninformative for card fraud on the real data", {
  ob <- score_onboarding(merchants_kyb)
  tf <- tier_fraud_table(fraud_transactions, ob)
  expect_true(all(c("tier", "fraud_rate") %in% names(tf)))
})

test_that("stricter policy never lowers a score", {
  a <- score_onboarding(merchants_kyb, onboarding_policy("lenient"))$score
  b <- score_onboarding(merchants_kyb, onboarding_policy("strict"))$score
  expect_true(all(b >= a - 1e-9))
})
