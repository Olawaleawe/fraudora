ACTION_LEVELS <- c("STANDARD", "ENHANCED", "RESERVE", "HOLD", "BLOCK")

#' What each merchant action means in practice
#'
#' @return A data frame with the action and the recommended treatment.
#' @examples
#' action_playbook()
#' @export
action_playbook <- function() {
  data.frame(
    action = ACTION_LEVELS,
    treatment = c(
      "Normal limits and settlement. Routine monitoring.",
      "Weekly deviation review and tighter velocity limits.",
      "Rolling reserve, lower daily limits and monthly review by a risk analyst.",
      "Hold settlements and escalate to compliance for review.",
      "Sanctions match. Do not onboard or process."
    ),
    stringsAsFactors = FALSE
  )
}

#' Combine merchant signals into one score and an action
#'
#' The composite is a weighted mean of three scores on a 0 to 100 scale: the
#' onboarding compliance score, the percentile of the chargeback-risk score and
#' the percentile of the drift index.
#' \deqn{S = 0.40\,C + 0.35\,P_{chargeback} + 0.25\,P_{drift}.}
#' The percentiles are measured within the portfolio, so the composite ranks
#' merchants against each other. A sanctions match is always \code{BLOCK}.
#'
#' @param compliance Compliance score (0 to 100) per merchant.
#' @param chargeback_risk Chargeback-risk score per merchant (any scale; it is
#'   converted to a percentile). \code{NULL} drops the component.
#' @param drift Drift index per merchant. \code{NULL} drops the component.
#' @param weights Named weights \code{compliance}, \code{chargeback},
#'   \code{drift}. Components that are missing are dropped and the remaining
#'   weights rescaled.
#' @param thresholds Composite scores at which the action becomes
#'   \code{ENHANCED}, \code{RESERVE} and \code{HOLD}.
#' @param hard_stop Logical vector; \code{TRUE} forces \code{BLOCK}.
#' @return A data frame with \code{composite} (0 to 100) and \code{action}
#'   (an ordered factor).
#' @examples
#' composite_risk(compliance = c(0, 20, 60), chargeback_risk = c(.01, .05, .2),
#'                drift = c(5, 20, 60), hard_stop = c(FALSE, FALSE, TRUE))
#' @export
composite_risk <- function(compliance, chargeback_risk = NULL, drift = NULL,
                           weights = c(compliance = .40, chargeback = .35,
                                       drift = .25),
                           thresholds = c(enhanced = 45, reserve = 65, hold = 85),
                           hard_stop = NULL) {
  n <- length(compliance)
  parts <- list(compliance = compliance)
  if (!is.null(chargeback_risk)) parts$chargeback <- pct_rank(chargeback_risk)
  if (!is.null(drift)) parts$drift <- pct_rank(drift)
  w <- weights[names(parts)]
  w <- w / sum(w)
  M <- do.call(cbind, parts)
  M[is.na(M)] <- 0
  comp <- as.vector(M %*% w)
  hs <- if (is.null(hard_stop)) rep(FALSE, n) else as.logical(hard_stop)
  act <- ifelse(hs, "BLOCK",
                ifelse(comp >= thresholds[["hold"]], "HOLD",
                       ifelse(comp >= thresholds[["reserve"]], "RESERVE",
                              ifelse(comp >= thresholds[["enhanced"]],
                                     "ENHANCED", "STANDARD"))))
  data.frame(composite = comp, action = factor(act, ACTION_LEVELS, ordered = TRUE),
             stringsAsFactors = FALSE)
}

#' Run the full merchant lifecycle engine
#'
#' One call from onboarding to live behaviour:
#' \enumerate{
#'   \item score every transaction against its card baseline
#'     (\code{\link{score_deviation}});
#'   \item profile each merchant and compute its drift index
#'     (\code{\link{merchant_profile}}, \code{\link{merchant_drift}});
#'   \item score merchants with the onboarding policy
#'     (\code{\link{score_onboarding}});
#'   \item estimate chargeback risk out of fold
#'     (\code{\link{cv_chargeback_model}}), or with a model you supply;
#'   \item combine everything into a composite score and an action
#'     (\code{\link{composite_risk}}).
#' }
#' When transactions carry an \code{is_fraud} label the result also holds
#' validation figures, reported honestly: the onboarding score is tested against
#' card fraud, the chargeback model against chargebacks, and the deviation
#' score against card fraud.
#'
#' @param data A \code{\link{fraudora_data}} object (transactions and merchants).
#' @param policy An \code{\link{onboarding_policy}}.
#' @param weights Deviation weights from \code{\link{deviation_weights}}.
#' @param flag_threshold Deviation score at which a transaction counts as
#'   flagged.
#' @param chargeback_model Optional fitted \code{\link{fit_chargeback_model}}
#'   used to score merchants instead of cross-validation (for new merchants
#'   with no observed chargebacks).
#' @param chargeback_method \code{"ridge"} or \code{"ranger"} for the
#'   cross-validated model.
#' @param composite_weights,thresholds Passed to \code{\link{composite_risk}}.
#' @param alert_quantile Drift alert quantile.
#' @param seed Random seed for cross-validation.
#' @return An object of class \code{fraudora_lifecycle}: a list with
#'   \code{merchants} (one row per merchant with all scores and the action),
#'   \code{deviation} (transaction scores), \code{onboarding},
#'   \code{drift}, \code{chargeback} (cross-validation result or model),
#'   \code{validation} and \code{call parameters}.
#' @seealso \code{\link{summary.fraudora_lifecycle}},
#'   \code{\link{plot.fraudora_lifecycle}}
#' @examples
#' d <- fraudora_example(n_cards = 80)
#' lc <- merchant_lifecycle(d)
#' lc
#' table(lc$merchants$action)
#' @export
merchant_lifecycle <- function(data, policy = onboarding_policy(),
                               weights = deviation_weights(),
                               flag_threshold = 30, chargeback_model = NULL,
                               chargeback_method = c("ridge", "ranger"),
                               composite_weights = c(compliance = .40,
                                                     chargeback = .35,
                                                     drift = .25),
                               thresholds = c(enhanced = 45, reserve = 65,
                                              hold = 85),
                               alert_quantile = 0.9, seed = 1) {
  if (!inherits(data, "fraudora_data")) {
    stop("`data` must be a fraudora_data object. Use as_fraudora_data().",
         call. = FALSE)
  }
  if (is.null(data$merchants)) {
    stop("`data` has no merchant table. Supply merchants to as_fraudora_data().",
         call. = FALSE)
  }
  chargeback_method <- match.arg(chargeback_method)
  tx <- data$transactions
  mer <- data$merchants

  dev <- score_deviation(tx, weights)
  prof <- merchant_profile(tx, dev, flag_threshold)
  drift <- merchant_drift(prof, alert_quantile = alert_quantile)
  ob <- score_onboarding(mer, policy)

  cb <- NULL
  cb_score <- NULL
  if (!is.null(chargeback_model)) {
    cb <- chargeback_model
    cb_score <- predict(chargeback_model, mer)
  } else if ("chargeback_ratio" %in% names(mer)) {
    cb <- cv_chargeback_model(mer, method = chargeback_method, seed = seed)
    cb_score <- unname(cb$oof[mer$merchant_id])
  }

  idx <- match(mer$merchant_id, drift$merchant_id)
  drift_v <- drift$drift[idx]
  comp <- composite_risk(
    ob$compliance_score, cb_score, drift_v, composite_weights, thresholds,
    hard_stop = ob$hard_stop
  )
  out_m <- data.frame(
    merchant_id = mer$merchant_id,
    onboarding_score = ob$score, compliance_score = ob$compliance_score,
    tier = ob$tier, hard_stop = ob$hard_stop,
    chargeback_risk = if (is.null(cb_score)) NA_real_ else cb_score,
    drift = drift_v, drift_alert = drift$alert[idx],
    composite = comp$composite, action = comp$action,
    stringsAsFactors = FALSE
  )
  pj <- match(out_m$merchant_id, prof$merchant_id)
  out_m$n_txn <- prof$n_txn[pj]
  out_m$flag_share <- prof$flag_share[pj]
  if ("fraud_rate" %in% names(prof)) out_m$fraud_rate <- prof$fraud_rate[pj]

  val <- list()
  if ("is_fraud" %in% names(tx)) {
    pol_tx <- ob$score[match(tx$merchant_id, ob$merchant_id)]
    val$deviation_auc <- roc_auc(dev, tx$is_fraud)
    val$deviation_ap <- average_precision(dev, tx$is_fraud)
    val$onboarding_vs_card_fraud_auc <- roc_auc(pol_tx, tx$is_fraud)
    val$composite_vs_card_fraud_auc <- roc_auc(
      out_m$composite[match(tx$merchant_id, out_m$merchant_id)], tx$is_fraud)
    val$tier_fraud_table <- tier_fraud_table(tx, ob)
    val$drift_forward <- tryCatch(
      drift_validity(tx, dev, flag_threshold), error = function(e) NULL)
    if ("fraud_rate" %in% names(out_m)) {
      val$drift_same_window_spearman <- suppressWarnings(
        stats::cor(out_m$drift, out_m$fraud_rate, method = "spearman",
                   use = "complete.obs"))
    }
  }
  if (inherits(cb, "fraudora_cv")) {
    val$chargeback_auc <- cb$auc
    val$chargeback_auc_sd <- cb$auc_sd
    val$chargeback_prevalence <- cb$prevalence
  }
  structure(list(
    merchants = out_m, deviation = dev, onboarding = ob, drift = drift,
    chargeback = cb, validation = val, profile = prof,
    params = list(flag_threshold = flag_threshold, thresholds = thresholds,
                  composite_weights = composite_weights,
                  chargeback_method = chargeback_method,
                  n_transactions = nrow(tx), n_merchants = nrow(mer))
  ), class = "fraudora_lifecycle")
}

#' @export
print.fraudora_lifecycle <- function(x, ...) {
  m <- x$merchants
  cat("<fraudora_lifecycle>\n")
  cat("  merchants:", format(nrow(m), big.mark = ","),
      "| transactions scored:", format(x$params$n_transactions, big.mark = ","),
      "\n")
  tb <- table(m$action)
  cat("  actions  :", paste(names(tb), as.vector(tb), sep = " ", collapse = " | "),
      "\n")
  cat("  drift alerts:", sum(m$drift_alert, na.rm = TRUE),
      "| onboarding tiers:",
      paste(names(table(m$tier)), as.vector(table(m$tier)), collapse = " | "),
      "\n")
  invisible(x)
}

#' Summarise a lifecycle run, including validation
#'
#' @param object A \code{\link{merchant_lifecycle}} result.
#' @param ... Unused.
#' @return An object of class \code{summary.fraudora_lifecycle}.
#' @export
summary.fraudora_lifecycle <- function(object, ...) {
  m <- object$merchants
  v <- object$validation
  top <- m[order(-m$composite), ]
  top <- utils::head(top[, c("merchant_id", "composite", "action", "onboarding_score",
                             "chargeback_risk", "drift")], 10)
  out <- list(actions = table(m$action), validation = v, top_merchants = top,
              params = object$params)
  class(out) <- "summary.fraudora_lifecycle"
  out
}

#' @export
print.summary.fraudora_lifecycle <- function(x, ...) {
  v <- x$validation
  cat("Fraudora lifecycle summary\n\nActions\n")
  print(x$actions)
  if (length(v)) {
    cat("\nValidation against labels in the data\n")
    if (!is.null(v$deviation_auc)) {
      cat(sprintf("  Deviation score vs card fraud            AUC %.3f  AP %.3f\n",
                  v$deviation_auc, v$deviation_ap))
      cat(sprintf("  Onboarding score vs card fraud           AUC %.3f\n",
                  v$onboarding_vs_card_fraud_auc))
      cat(sprintf("  Composite merchant score vs card fraud   AUC %.3f\n",
                  v$composite_vs_card_fraud_auc))
    }
    if (!is.null(v$chargeback_auc)) {
      cat(sprintf("  Onboarding data vs high chargebacks      AUC %.3f (SD %.3f)\n",
                  v$chargeback_auc, v$chargeback_auc_sd))
    }
    if (!is.null(v$drift_forward)) {
      d <- v$drift_forward
      cat(sprintf("  Early drift vs later fraud               rho %.3f, txn AUC %.3f\n",
                  d$spearman_early_drift_vs_late_fraud,
                  d$late_txn_auc_early_drift))
    }
    if (!is.null(v$drift_same_window_spearman)) {
      cat(sprintf("  Drift vs fraud rate, same window         rho %.3f\n",
                  v$drift_same_window_spearman))
    }
    cat("\nReading: onboarding checks matter for compliance and chargebacks, but\n",
        "an onboarding score near 0.5 AUC against card fraud means it should not\n",
        "be used alone to forecast fraud. Behaviour after approval carries that\n",
        "signal.\n", sep = "")
  }
  cat("\nHighest-risk merchants\n")
  tp <- x$top_merchants
  tp$composite <- round(tp$composite, 1)
  tp$chargeback_risk <- round(tp$chargeback_risk, 3)
  tp$drift <- round(tp$drift, 1)
  print(tp, row.names = FALSE)
  invisible(x)
}

#' Convert a lifecycle result to a data frame
#'
#' @param x A \code{\link{merchant_lifecycle}} result.
#' @param row.names,optional,... Unused.
#' @return The merchant table.
#' @export
as.data.frame.fraudora_lifecycle <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$merchants
}

#' Write a lifecycle report
#'
#' Produces a compact, self-contained HTML report (no external files needed)
#' with the action counts, validation figures and the highest-risk merchants.
#'
#' @param x A \code{\link{merchant_lifecycle}} result.
#' @param file Output path (\code{.html}).
#' @param title Report title.
#' @param n_top Number of highest-risk merchants to list.
#' @return The path, invisibly.
#' @examples
#' d <- fraudora_example(n_cards = 60)
#' lc <- merchant_lifecycle(d)
#' f <- lifecycle_report(lc, tempfile(fileext = ".html"))
#' file.exists(f)
#' @export
lifecycle_report <- function(x, file = "fraudora_report.html",
                             title = "Fraudora lifecycle report", n_top = 15) {
  stopifnot(inherits(x, "fraudora_lifecycle"))
  esc <- function(s) {
    s <- gsub("&", "&amp;", as.character(s), fixed = TRUE)
    s <- gsub("<", "&lt;", s, fixed = TRUE)
    gsub(">", "&gt;", s, fixed = TRUE)
  }
  tbl <- function(df) {
    h <- paste0("<tr>", paste0("<th>", esc(names(df)), "</th>", collapse = ""), "</tr>")
    r <- apply(df, 1, function(row) {
      paste0("<tr>", paste0("<td>", esc(row), "</td>", collapse = ""), "</tr>")
    })
    paste0("<table>", h, paste(r, collapse = ""), "</table>")
  }
  m <- x$merchants
  act <- as.data.frame(table(action = m$action), stringsAsFactors = FALSE)
  names(act)[2] <- "merchants"
  v <- x$validation
  vals <- data.frame(
    check = c("Deviation score vs card fraud (AUC)",
              "Onboarding score vs card fraud (AUC)",
              "Onboarding data vs high chargebacks (AUC)",
              "Early drift vs later fraud (Spearman rho)"),
    value = c(
      if (is.null(v$deviation_auc)) "n/a" else sprintf("%.3f", v$deviation_auc),
      if (is.null(v$onboarding_vs_card_fraud_auc)) "n/a" else
        sprintf("%.3f", v$onboarding_vs_card_fraud_auc),
      if (is.null(v$chargeback_auc)) "n/a" else sprintf("%.3f", v$chargeback_auc),
      if (is.null(v$drift_forward)) "n/a" else
        sprintf("%.3f", v$drift_forward$spearman_early_drift_vs_late_fraud)),
    stringsAsFactors = FALSE
  )
  top <- utils::head(m[order(-m$composite), ], n_top)
  top <- data.frame(
    merchant = top$merchant_id, composite = sprintf("%.1f", top$composite),
    action = as.character(top$action),
    onboarding = sprintf("%.0f", top$onboarding_score),
    chargeback_risk = sprintf("%.3f", top$chargeback_risk),
    drift = sprintf("%.1f", top$drift), stringsAsFactors = FALSE)
  html <- c(
    "<!DOCTYPE html><html><head><meta charset='utf-8'>",
    paste0("<title>", esc(title), "</title>"),
    "<style>body{font-family:Arial,sans-serif;max-width:860px;margin:2em auto;color:#222}",
    "h1{font-size:1.6em}h2{margin-top:1.6em;font-size:1.15em}",
    "table{border-collapse:collapse;width:100%;font-size:.9em}",
    "th,td{border-bottom:1px solid #ddd;padding:6px 8px;text-align:left}",
    "th{background:#f3f5f8}.note{color:#555;font-size:.9em}</style></head><body>",
    paste0("<h1>", esc(title), "</h1>"),
    paste0("<p class='note'>", x$params$n_merchants, " merchants and ",
           format(x$params$n_transactions, big.mark = ","),
           " transactions. Generated ", format(Sys.Date()), " by fraudora ",
           as.character(utils::packageVersion("fraudora")), ".</p>"),
    "<h2>Actions</h2>", tbl(act),
    "<h2>Validation against labels in the data</h2>", tbl(vals),
    "<p class='note'>An onboarding score near 0.5 AUC against card fraud means it ",
    "does not forecast card fraud. Its job is compliance and chargeback risk.</p>",
    "<h2>Highest-risk merchants</h2>", tbl(top),
    "<p class='note'>Scores support analyst decisions and do not replace them. ",
    "Results on simulated data show behaviour, not performance on a real ",
    "portfolio.</p></body></html>"
  )
  writeLines(html, file)
  invisible(file)
}
