#' Simulated card transactions
#'
#' A synthetic payment dataset of 60,000 card transactions made between
#' 1 January and 2 March 2024 by 924 cards on 1,725 merchants. About 4.5\% of
#' transactions are labelled as fraud. Nothing in the data describes a real
#' cardholder, merchant or company.
#'
#' @format A data frame with 60,000 rows and 28 columns:
#' \describe{
#'   \item{transaction_id}{Integer identifier.}
#'   \item{account_id, card_id, merchant_id}{Account, card and merchant keys.}
#'   \item{transaction_timestamp}{Time of the transaction (POSIXct, UTC).}
#'   \item{transaction_amount}{Amount.}
#'   \item{channel, entry_mode}{Channel (POS, ECOM or ATM) and card entry mode.}
#'   \item{txn_count_1min, txn_count_5min}{Earlier transactions by the same
#'     card in the last minute and five minutes.}
#'   \item{avg_txn_amount_30d, max_txn_amount_90d}{Card spending summaries.}
#'   \item{merchant_category_code, merchant_country, cardholder_country}{Merchant
#'     category and countries.}
#'   \item{merchant_fraud_rate_30d}{Recent fraud rate of the merchant.}
#'   \item{is_new_merchant, is_new_device, historical_fraud_flag}{0/1 flags.}
#'   \item{cross_border_flag, device_country_mismatch}{0/1 flags.}
#'   \item{distance_from_last_txn_km, time_since_last_txn_sec}{Distance and
#'     elapsed time since the card's previous transaction.}
#'   \item{cvv_result, cvv_fail_count_24h}{CVV outcome and failures in 24 hours.}
#'   \item{card_age_days, account_age_days}{Ages in days.}
#'   \item{is_fraud}{1 for fraud, 0 otherwise.}
#' }
#' @source Simulated by the package authors.
#' @seealso \code{\link{merchants_kyb}}, \code{\link{fraudora_example}}
#' @examples
#' dim(fraud_transactions)
#' mean(fraud_transactions$is_fraud)
"fraud_transactions"

#' Simulated merchant onboarding (KYB) profiles
#'
#' One row per merchant in \code{\link{fraud_transactions}}, with the
#' know-your-business facts an onboarding team would hold, the observed
#' 90-day chargeback and refund ratios, and the synthetic onboarding tier and
#' score that came with the data. The data are synthetic.
#'
#' @format A data frame with 1,725 rows and 26 columns:
#' \describe{
#'   \item{merchant_id, country, mcc}{Merchant key, country and category code.}
#'   \item{status}{Registry status: \code{verified_active},
#'     \code{pending_verification}, \code{could_not_verify} or
#'     \code{inactive_or_dissolved}.}
#'   \item{inc_days}{Days since incorporation.}
#'   \item{directors}{Number of directors.}
#'   \item{dir_verified, ubo_verified}{1 when directors or ultimate beneficial
#'     owners are identity verified.}
#'   \item{pep, sanctions, adverse_media}{1 for a politically exposed director,
#'     a sanctions list match, or adverse media.}
#'   \item{ownership_change}{1 for an ownership change in the last 12 months.}
#'   \item{address_verified, bank_match, legal_verified}{1 when the business
#'     address, bank account name and legal name are verified.}
#'   \item{website, website_age_days, domain_email, domain_match}{Website
#'     evidence.}
#'   \item{chargeback_ratio, refund_ratio}{Observed 90-day ratios.}
#'   \item{monthly_volume}{Estimated monthly transaction volume.}
#'   \item{dataset_tier, dataset_score}{Synthetic onboarding tier and score
#'     supplied with the data.}
#'   \item{txn_count, fraud_count}{Transactions and frauds observed in
#'     \code{\link{fraud_transactions}}. Useful for checking results, not for
#'     modelling.}
#' }
#' @source Simulated by the package authors.
#' @seealso \code{\link{fraud_transactions}}
#' @examples
#' table(merchants_kyb$status)
"merchants_kyb"

# ---------------------------------------------------------------------------

#' Bundle transactions and merchants into one object
#'
#' \code{as_fraudora_data} checks that the tables have the columns the engines
#' need and returns an object that \code{\link{merchant_lifecycle}} accepts.
#'
#' @param transactions A data frame of transactions. Required columns:
#'   \code{card_id}, \code{merchant_id}, \code{transaction_id},
#'   \code{transaction_timestamp}, \code{transaction_amount}. The deviation
#'   engine also uses \code{channel}, \code{entry_mode}, \code{cvv_result},
#'   \code{cvv_fail_count_24h}, \code{txn_count_1min}, \code{txn_count_5min},
#'   \code{avg_txn_amount_30d}, \code{is_new_device},
#'   \code{device_country_mismatch}, \code{cross_border_flag},
#'   \code{distance_from_last_txn_km}, \code{time_since_last_txn_sec},
#'   \code{merchant_category_code} and \code{merchant_country}. An
#'   \code{is_fraud} column is optional and only needed for validation.
#' @param merchants Optional data frame of merchant onboarding facts. See
#'   \code{\link{merchants_kyb}} for the columns.
#' @return An object of class \code{fraudora_data}: a list with
#'   \code{transactions} and \code{merchants}.
#' @aliases fraudora_data
#' @examples
#' d <- as_fraudora_data(fraud_transactions[1:2000, ], merchants_kyb)
#' d
#' @export
as_fraudora_data <- function(transactions, merchants = NULL) {
  tx <- check_transactions(transactions)
  if (!is.null(merchants)) merchants <- check_merchants(merchants)
  structure(list(transactions = tx, merchants = merchants),
            class = "fraudora_data")
}

#' @export
print.fraudora_data <- function(x, ...) {
  tx <- x$transactions
  cat("<fraudora_data>\n")
  cat("  transactions:", format(nrow(tx), big.mark = ","),
      "| cards:", format(length(unique(tx$card_id)), big.mark = ","),
      "| merchants:", format(length(unique(tx$merchant_id)), big.mark = ","), "\n")
  rng <- range(tx$transaction_timestamp)
  cat("  period      :", format(rng[1], "%Y-%m-%d"), "to",
      format(rng[2], "%Y-%m-%d"), "\n")
  if ("is_fraud" %in% names(tx)) {
    cat("  fraud       :", format(sum(tx$is_fraud), big.mark = ","), "(",
        fmt_pct(mean(tx$is_fraud), 2), ")\n")
  }
  if (!is.null(x$merchants)) {
    cat("  merchant profiles:", format(nrow(x$merchants), big.mark = ","), "\n")
  } else {
    cat("  merchant profiles: none\n")
  }
  invisible(x)
}

#' @export
summary.fraudora_data <- function(object, ...) {
  tx <- object$transactions
  out <- list(
    n_transactions = nrow(tx),
    n_cards = length(unique(tx$card_id)),
    n_merchants = length(unique(tx$merchant_id)),
    period = range(tx$transaction_timestamp),
    amount = summary(tx$transaction_amount),
    channel = if ("channel" %in% names(tx)) table(tx$channel) else NULL,
    fraud_rate = if ("is_fraud" %in% names(tx)) mean(tx$is_fraud) else NA_real_
  )
  class(out) <- "summary.fraudora_data"
  out
}

#' @export
print.summary.fraudora_data <- function(x, ...) {
  cat("Fraudora data summary\n")
  cat("  transactions:", format(x$n_transactions, big.mark = ","), "\n")
  cat("  cards       :", format(x$n_cards, big.mark = ","), "\n")
  cat("  merchants   :", format(x$n_merchants, big.mark = ","), "\n")
  cat("  period      :", format(x$period[1], "%Y-%m-%d"), "to",
      format(x$period[2], "%Y-%m-%d"), "\n")
  if (!is.na(x$fraud_rate)) cat("  fraud rate  :", fmt_pct(x$fraud_rate, 2), "\n")
  cat("  amount quantiles:\n")
  print(x$amount)
  if (!is.null(x$channel)) {
    cat("  channels:\n")
    print(x$channel)
  }
  invisible(x)
}

TX_REQUIRED <- c("card_id", "merchant_id", "transaction_id",
                 "transaction_timestamp", "transaction_amount")

TX_DEVIATION <- c("channel", "entry_mode", "cvv_result", "cvv_fail_count_24h",
                  "txn_count_1min", "txn_count_5min", "avg_txn_amount_30d",
                  "is_new_device", "device_country_mismatch",
                  "cross_border_flag", "distance_from_last_txn_km",
                  "time_since_last_txn_sec", "merchant_category_code",
                  "merchant_country")

#' Validate transaction and merchant tables
#'
#' @param x A data frame.
#' @param deviation If \code{TRUE}, also require the columns the deviation
#'   engine uses.
#' @return The data frame, with \code{transaction_timestamp} converted to
#'   POSIXct (UTC). An error names any missing or invalid column.
#' @examples
#' tx <- check_transactions(fraud_transactions[1:100, ])
#' class(tx$transaction_timestamp)
#' @export
check_transactions <- function(x, deviation = FALSE) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  require_cols(x, TX_REQUIRED, "transactions")
  if (deviation) require_cols(x, TX_DEVIATION, "transactions")
  x$transaction_timestamp <- parse_timestamp(x$transaction_timestamp)
  if (anyNA(x$transaction_amount)) {
    stop("transaction_amount contains missing values.", call. = FALSE)
  }
  if (anyDuplicated(x$transaction_id)) {
    warning("transaction_id is not unique; ties in time are broken by row ",
            "order.", call. = FALSE)
  }
  x
}

#' @rdname check_transactions
#' @export
check_merchants <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  require_cols(x, "merchant_id", "merchants")
  if (anyDuplicated(x$merchant_id)) {
    stop("merchants has duplicated merchant_id values.", call. = FALSE)
  }
  x
}

#' Read an enriched Fraudora CSV file
#'
#' Reads a transaction file that carries merchant onboarding columns with the
#' \code{merchant_} prefix (as in the simulated enriched dataset), splits it
#' into a transaction table and a merchant table, and returns a
#' \code{\link{fraudora_data}} object. A plain transaction file with no
#' merchant columns also works and gives \code{merchants = NULL}.
#'
#' @param path Path to the CSV file.
#' @param ... Passed to \code{\link[utils]{read.csv}}.
#' @return An object of class \code{fraudora_data}.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(head(fraud_transactions, 200), f, row.names = FALSE)
#' read_fraudora_csv(f)
#' @export
read_fraudora_csv <- function(path, ...) {
  raw <- utils::read.csv(path, stringsAsFactors = FALSE, ...)
  require_cols(raw, c("transaction_timestamp"), "the CSV file")
  raw$transaction_timestamp <- parse_timestamp(raw$transaction_timestamp)
  kyb_map <- c(
    status = "merchant_registration_status",
    inc_days = "merchant_incorporation_age_days",
    directors = "merchant_director_count",
    dir_verified = "merchant_director_identity_verified",
    ubo_verified = "merchant_ubo_verified",
    pep = "merchant_director_pep_flag",
    sanctions = "merchant_sanctions_match_flag",
    adverse_media = "merchant_adverse_media_flag",
    ownership_change = "merchant_ownership_change_last_12m_flag",
    address_verified = "merchant_business_address_verified",
    bank_match = "merchant_bank_account_name_match_flag",
    website = "merchant_website_present_flag",
    website_age_days = "merchant_website_age_days",
    domain_email = "merchant_domain_email_flag",
    domain_match = "merchant_domain_matches_legal_name_flag",
    legal_verified = "merchant_legal_name_verified_flag",
    chargeback_ratio = "merchant_chargeback_ratio_90d",
    refund_ratio = "merchant_refund_ratio_90d",
    monthly_volume = "merchant_monthly_transaction_volume_est",
    dataset_tier = "merchant_onboarding_risk_tier_synthetic",
    dataset_score = "merchant_onboarding_risk_score_synthetic"
  )
  has_kyb <- "merchant_registration_status" %in% names(raw) &&
    "merchant_id" %in% names(raw)
  merchants <- NULL
  if (has_kyb) {
    o <- order(raw$merchant_id, raw$transaction_timestamp)
    m <- raw[o, ]
    m <- m[!duplicated(m$merchant_id), ]
    merchants <- data.frame(
      merchant_id = m$merchant_id,
      country = if ("merchant_country" %in% names(m)) m$merchant_country else NA,
      mcc = if ("merchant_category_code" %in% names(m))
        as.character(m$merchant_category_code) else NA_character_,
      stringsAsFactors = FALSE
    )
    for (nm in names(kyb_map)) {
      src <- kyb_map[[nm]]
      if (src %in% names(m)) merchants[[nm]] <- m[[src]]
    }
    rownames(merchants) <- NULL
    drop <- grep("^merchant_(company|registration|onboarding|profile|chargeback|refund|monthly|incorporation|director|ubo|sanctions|adverse|ownership|business|bank|website|domain|legal)",
                 names(raw))
    raw <- raw[, -drop, drop = FALSE]
  }
  if ("merchant_category_code" %in% names(raw)) {
    raw$merchant_category_code <- as.character(raw$merchant_category_code)
  }
  as_fraudora_data(raw, merchants)
}

#' A small slice of the bundled data for examples
#'
#' Returns the transactions of an evenly spaced subset of cards, together with
#' the merchants they used. Quick to score, so it is used throughout the
#' examples.
#'
#' @param n_cards Number of cards to keep.
#' @return An object of class \code{fraudora_data}.
#' @examples
#' d <- fraudora_example(n_cards = 30)
#' d
#' @export
fraudora_example <- function(n_cards = 60) {
  tx <- get("fraud_transactions", envir = asNamespace("fraudora"))
  mk <- get("merchants_kyb", envir = asNamespace("fraudora"))
  cards <- sort(unique(tx$card_id))
  n_cards <- min(n_cards, length(cards))
  pick <- cards[unique(round(seq(1, length(cards), length.out = n_cards)))]
  tx <- tx[tx$card_id %in% pick, ]
  mk <- mk[mk$merchant_id %in% tx$merchant_id, ]
  rownames(tx) <- NULL
  rownames(mk) <- NULL
  as_fraudora_data(tx, mk)
}
