# Builds the two bundled datasets from the simulated enriched file.
#
# Usage (from the package root):
#   Rscript data-raw/build_data.R path/to/fraud_dataset_merchant_onboarding_enriched.csv
#
# The source file is fully synthetic (60,000 transactions, 1,725 merchants,
# 924 cards, 1 January to 2 March 2024). Nothing in it describes a real
# cardholder, merchant or company.

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[1] else "fraud_dataset_merchant_onboarding_enriched.csv"
raw <- utils::read.csv(src, stringsAsFactors = FALSE)

ts <- as.POSIXct(raw$transaction_timestamp, format = "%m/%d/%Y %H:%M", tz = "UTC")
stopifnot(!anyNA(ts))

tx_cols <- c(
  "transaction_id", "account_id", "card_id", "merchant_id",
  "transaction_amount", "channel", "entry_mode", "txn_count_1min",
  "txn_count_5min", "avg_txn_amount_30d", "max_txn_amount_90d",
  "merchant_category_code", "merchant_fraud_rate_30d", "is_new_merchant",
  "merchant_country", "cardholder_country", "cross_border_flag",
  "distance_from_last_txn_km", "time_since_last_txn_sec", "is_new_device",
  "device_country_mismatch", "cvv_result", "cvv_fail_count_24h",
  "card_age_days", "account_age_days", "historical_fraud_flag", "is_fraud"
)
fraud_transactions <- raw[, tx_cols]
fraud_transactions$transaction_timestamp <- ts
fraud_transactions <- fraud_transactions[, c(
  "transaction_id", "account_id", "card_id", "merchant_id",
  "transaction_timestamp", setdiff(tx_cols, c(
    "transaction_id", "account_id", "card_id", "merchant_id"
  ))
)]
fraud_transactions$merchant_category_code <-
  as.character(fraud_transactions$merchant_category_code)
fraud_transactions <- fraud_transactions[
  order(fraud_transactions$transaction_timestamp,
        fraud_transactions$transaction_id), ]
rownames(fraud_transactions) <- NULL

first <- function(x) x[1]
m <- raw[order(raw$merchant_id, ts), ]
keep <- !duplicated(m$merchant_id)
m1 <- m[keep, ]
merchants_kyb <- data.frame(
  merchant_id      = m1$merchant_id,
  country          = m1$merchant_country,
  mcc              = as.character(m1$merchant_category_code),
  status           = m1$merchant_registration_status,
  inc_days         = m1$merchant_incorporation_age_days,
  directors        = m1$merchant_director_count,
  dir_verified     = m1$merchant_director_identity_verified,
  ubo_verified     = m1$merchant_ubo_verified,
  pep              = m1$merchant_director_pep_flag,
  sanctions        = m1$merchant_sanctions_match_flag,
  adverse_media    = m1$merchant_adverse_media_flag,
  ownership_change = m1$merchant_ownership_change_last_12m_flag,
  address_verified = m1$merchant_business_address_verified,
  bank_match       = m1$merchant_bank_account_name_match_flag,
  website          = m1$merchant_website_present_flag,
  website_age_days = m1$merchant_website_age_days,
  domain_email     = m1$merchant_domain_email_flag,
  domain_match     = m1$merchant_domain_matches_legal_name_flag,
  legal_verified   = m1$merchant_legal_name_verified_flag,
  chargeback_ratio = m1$merchant_chargeback_ratio_90d,
  refund_ratio     = m1$merchant_refund_ratio_90d,
  monthly_volume   = m1$merchant_monthly_transaction_volume_est,
  dataset_tier     = m1$merchant_onboarding_risk_tier_synthetic,
  dataset_score    = m1$merchant_onboarding_risk_score_synthetic,
  stringsAsFactors = FALSE
)
n_tx <- table(fraud_transactions$merchant_id)
n_fr <- tapply(fraud_transactions$is_fraud, fraud_transactions$merchant_id, sum)
merchants_kyb$txn_count   <- as.integer(n_tx[merchants_kyb$merchant_id])
merchants_kyb$fraud_count <- as.integer(n_fr[merchants_kyb$merchant_id])
rownames(merchants_kyb) <- NULL

dir.create("data", showWarnings = FALSE)
save(fraud_transactions, file = "data/fraud_transactions.rda",
     compress = "xz", compression_level = 9)
save(merchants_kyb, file = "data/merchants_kyb.rda",
     compress = "xz", compression_level = 9)
cat("transactions:", nrow(fraud_transactions), "merchants:", nrow(merchants_kyb), "\n")
cat("fraud rate:", mean(fraud_transactions$is_fraud), "\n")
print(file.size(list.files("data", full.names = TRUE)))
