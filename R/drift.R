#' Behavioural profile of each merchant
#'
#' Summarises what each merchant has actually processed: volume, median ticket,
#' e-commerce share, cross-border share and, when a deviation score is supplied,
#' the share of its transactions that were flagged.
#'
#' @param transactions Transactions with \code{merchant_id},
#'   \code{transaction_amount}, \code{channel}, \code{cross_border_flag} and
#'   \code{merchant_category_code}. \code{is_fraud} is used when present.
#' @param deviation Optional deviation scores (one per transaction, same row
#'   order), usually from \code{\link{score_deviation}}.
#' @param flag_threshold A transaction is flagged when its deviation score is at
#'   least this value.
#' @return A data frame with one row per merchant: \code{merchant_id},
#'   \code{mcc}, \code{n_txn}, \code{ticket}, \code{ecom_share},
#'   \code{xb_share}, \code{flag_share}, \code{mcc_ticket} (median ticket of
#'   the merchant's category) and, when labels exist, \code{fraud_rate}.
#' @examples
#' d <- fraudora_example(n_cards = 60)
#' dev <- score_deviation(d$transactions)
#' head(merchant_profile(d$transactions, dev))
#' @export
merchant_profile <- function(transactions, deviation = NULL, flag_threshold = 30) {
  tx <- check_transactions(transactions)
  require_cols(tx, c("channel", "cross_border_flag", "merchant_category_code"),
               "transactions")
  if (!is.null(deviation) && length(deviation) != nrow(tx)) {
    stop("`deviation` must have one score per transaction.", call. = FALSE)
  }
  o <- order(tx$transaction_timestamp, tx$transaction_id)
  tx <- tx[o, ]
  flag <- if (is.null(deviation)) rep(NA_real_, nrow(tx)) else
    as.numeric(deviation[o] >= flag_threshold)
  g <- factor(tx$merchant_id, levels = unique(tx$merchant_id))
  first_mcc <- tx$merchant_category_code[!duplicated(g)]
  out <- data.frame(
    merchant_id = levels(g),
    mcc = as.character(first_mcc),
    n_txn = as.vector(table(g)),
    ticket = as.vector(tapply(tx$transaction_amount, g, stats::median)),
    ecom_share = as.vector(tapply(tx$channel == "ECOM", g, mean)),
    xb_share = as.vector(tapply(tx$cross_border_flag, g, mean)),
    flag_share = if (is.null(deviation)) NA_real_ else
      as.vector(tapply(flag, g, mean)),
    stringsAsFactors = FALSE
  )
  if ("is_fraud" %in% names(tx)) {
    out$fraud_rate <- as.vector(tapply(tx$is_fraud, g, mean))
  }
  out$mcc_ticket <- stats::ave(out$ticket, out$mcc, FUN = stats::median)
  out
}

#' Merchant drift index
#'
#' After approval, a merchant can change: more flagged transactions, a shift to
#' e-commerce or cross-border sales, or tickets far above those of similar
#' merchants. The drift index measures how far a merchant sits above its peers
#' on four signals, each scaled with a robust z-score (median and median
#' absolute deviation), clipped to 0..6 and rescaled to 0..1:
#' \deqn{D = 100\,(0.4\,z_{flag} + 0.2\,z_{ecom} + 0.2\,z_{xb} + 0.2\,z_{ticket}).}
#'
#' @param profile Result of \code{\link{merchant_profile}} computed with a
#'   deviation score.
#' @param weights Weights for \code{flag}, \code{ecom}, \code{xb} and
#'   \code{ticket}. Rescaled to sum to one.
#' @param alert_quantile Merchants at or above this quantile of the index raise
#'   an alert.
#' @return A data frame of class \code{fraudora_drift} with \code{merchant_id},
#'   \code{drift} (0 to 100) and \code{alert}, plus the four scaled components.
#'   The alert cut-off is stored in the \code{"cutoff"} attribute.
#' @examples
#' d <- fraudora_example(n_cards = 80)
#' dev <- score_deviation(d$transactions)
#' dr <- merchant_drift(merchant_profile(d$transactions, dev))
#' dr
#' @export
merchant_drift <- function(profile,
                           weights = c(flag = .4, ecom = .2, xb = .2, ticket = .2),
                           alert_quantile = 0.9) {
  require_cols(profile, c("merchant_id", "flag_share", "ecom_share", "xb_share",
                          "ticket", "mcc_ticket"), "profile")
  if (all(is.na(profile$flag_share))) {
    stop("`profile` needs flag_share. Build it with a deviation score: ",
         "merchant_profile(transactions, deviation).", call. = FALSE)
  }
  w <- weights / sum(weights)
  z <- cbind(
    flag = robust_unit(profile$flag_share),
    ecom = robust_unit(profile$ecom_share),
    xb = robust_unit(profile$xb_share),
    ticket = robust_unit(profile$ticket / profile$mcc_ticket)
  )
  drift <- 100 * as.vector(z %*% w[colnames(z)])
  cutoff <- stats::quantile(drift, alert_quantile, na.rm = TRUE, names = FALSE)
  out <- data.frame(merchant_id = profile$merchant_id, drift = drift,
                    alert = drift >= cutoff, z_flag = z[, "flag"],
                    z_ecom = z[, "ecom"], z_xb = z[, "xb"],
                    z_ticket = z[, "ticket"], stringsAsFactors = FALSE)
  attr(out, "cutoff") <- cutoff
  class(out) <- c("fraudora_drift", "data.frame")
  out
}

#' @export
print.fraudora_drift <- function(x, ...) {
  cat("<fraudora_drift>", nrow(x), "merchants | alert cut-off",
      sprintf("%.1f", attr(x, "cutoff")), "|", sum(x$alert), "alerts\n")
  y <- as.data.frame(x)
  attr(y, "cutoff") <- NULL
  y <- y[order(-y$drift), c("merchant_id", "drift", "alert")]
  y$drift <- round(y$drift, 1)
  print(utils::head(y, 6), row.names = FALSE)
  if (nrow(x) > 6) cat("  ... (highest drift first)\n")
  invisible(x)
}

#' Does early drift predict later fraud?
#'
#' A forward test of the drift index. Transactions are split at the median day.
#' The index is computed on the early half only and compared with what
#' happened in the later half. This is the honest test of whether drift is an
#' early warning, as opposed to a description of the same window it was
#' computed on.
#'
#' @param transactions Transactions with \code{is_fraud}.
#' @param deviation Deviation scores for the transactions.
#' @param flag_threshold Flag threshold used to build the profile.
#' @param split Quantile of days at which to split.
#' @return A list with \code{spearman_early_drift_vs_late_fraud} (merchant
#'   level rank correlation), \code{late_txn_auc_early_drift} (AUC of early
#'   drift for later transactions), the number of merchants used, and the split
#'   day.
#' @examples
#' d <- fraudora_example(n_cards = 100)
#' dev <- score_deviation(d$transactions)
#' drift_validity(d$transactions, dev)
#' @export
drift_validity <- function(transactions, deviation, flag_threshold = 30,
                           split = 0.5) {
  tx <- check_transactions(transactions)
  require_cols(tx, "is_fraud", "transactions")
  tx$.dev <- deviation
  day <- as.numeric(difftime(tx$transaction_timestamp,
                             min(tx$transaction_timestamp), units = "days"))
  cut <- stats::quantile(day, split, names = FALSE)
  early <- tx[day <= cut, ]
  late <- tx[day > cut, ]
  pe <- merchant_profile(early, early$.dev, flag_threshold)
  dr <- merchant_drift(pe)
  lf <- tapply(late$is_fraud, late$merchant_id, mean)
  j <- match(names(lf), dr$merchant_id)
  keep <- !is.na(j)
  rho <- if (sum(keep) > 3) suppressWarnings(
    stats::cor(dr$drift[j[keep]], as.vector(lf)[keep], method = "spearman")
  ) else NA_real_
  idx <- match(late$merchant_id, dr$merchant_id)
  d_txn <- dr$drift[idx]
  d_txn[is.na(d_txn)] <- 0
  list(
    spearman_early_drift_vs_late_fraud = rho,
    late_txn_auc_early_drift = roc_auc(d_txn, late$is_fraud),
    merchants_used = sum(keep), split_day = cut
  )
}
