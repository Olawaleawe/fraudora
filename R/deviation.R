#' Weights for the card deviation score
#'
#' The deviation score is a weighted mean of six components, each scaled to
#' 0..1: \code{amount} (amount against the card's own history), \code{ratio}
#' (amount against the 30-day mean), \code{velocity} (bursts of transactions),
#' \code{device} (new or mismatching device), \code{geo} (cross-border, new
#' country or an impossible jump) and \code{cvv} (CVV failures).
#'
#' @param preset One of \code{"balanced"}, \code{"velocity_heavy"},
#'   \code{"amount_heavy"} or \code{"identity_heavy"}.
#' @param ... Optional named overrides, for example \code{velocity = 0.4}. The
#'   result is rescaled to sum to one.
#' @return A named numeric vector that sums to one, class \code{fraudora_weights}.
#' @examples
#' deviation_weights()
#' deviation_weights("identity_heavy")
#' deviation_weights(velocity = 0.5)
#' @export
deviation_weights <- function(preset = c("balanced", "velocity_heavy",
                                         "amount_heavy", "identity_heavy"),
                              ...) {
  preset <- match.arg(preset)
  w <- switch(
    preset,
    balanced = c(amount = .15, ratio = .20, velocity = .30, device = .20,
                 geo = .05, cvv = .10),
    velocity_heavy = c(amount = .10, ratio = .15, velocity = .45, device = .15,
                       geo = .05, cvv = .10),
    amount_heavy = c(amount = .35, ratio = .30, velocity = .15, device = .10,
                     geo = .05, cvv = .05),
    identity_heavy = c(amount = .10, ratio = .10, velocity = .15, device = .35,
                       geo = .15, cvv = .15)
  )
  over <- list(...)
  if (length(over)) {
    if (is.null(names(over)) || !all(names(over) %in% names(w))) {
      stop("Unknown component. Use: ", paste(names(w), collapse = ", "),
           call. = FALSE)
    }
    w[names(over)] <- unlist(over)
  }
  if (any(w < 0)) stop("Weights must not be negative.", call. = FALSE)
  w <- w / sum(w)
  structure(w, class = c("fraudora_weights", "numeric"))
}

#' @export
print.fraudora_weights <- function(x, ...) {
  cat("<fraudora_weights>\n")
  print(round(unclass(x), 3))
  invisible(x)
}

#' Deviation components for every transaction
#'
#' Compares each transaction with the earlier behaviour of the same card. The
#' baseline for transaction \eqn{t} uses transactions \emph{before} \eqn{t} only
#' (ordered by timestamp, then transaction id), so scoring a stream gives the
#' same value that real-time scoring would have given. A card needs at least
#' \code{min_history} earlier transactions before the history-based components
#' switch on.
#'
#' The amount component uses a z-score of the amount against the card's earlier
#' mean and standard deviation, with the standard deviation floored at 30\% of
#' the mean so that very regular spenders do not produce extreme scores:
#' \deqn{z_t = \frac{a_t - \bar a_{<t}}{\max(s_{<t},\; 0.3\,\bar a_{<t})}.}
#'
#' @param transactions Transactions. See \code{\link{as_fraudora_data}} for the
#'   required columns.
#' @param min_history Earlier transactions needed before history-based
#'   components are used.
#' @return A data frame in the same row order as \code{transactions} with the
#'   six scaled components (\code{amount}, \code{ratio}, \code{velocity},
#'   \code{device}, \code{geo}, \code{cvv}) and the diagnostics
#'   \code{history_n}, \code{amount_z}, \code{hour_dev}, \code{new_channel},
#'   \code{new_entry}, \code{new_merchant}, \code{new_mcc} and
#'   \code{new_mcountry}. The diagnostics are not part of the score.
#' @examples
#' d <- fraudora_example(n_cards = 30)
#' f <- deviation_features(d$transactions)
#' head(f)
#' @export
deviation_features <- function(transactions, min_history = 5L) {
  tx <- check_transactions(transactions, deviation = TRUE)
  n <- nrow(tx)
  o <- order(tx$card_id, tx$transaction_timestamp, tx$transaction_id)
  s <- tx[o, ]
  g <- s$card_id
  amt <- s$transaction_amount
  k <- grp_prior_n(g)
  cs <- grp_cumsum(amt, g) - amt
  cs2 <- grp_cumsum(amt^2, g) - amt^2
  mu <- ifelse(k > 0, cs / pmax(k, 1), NA_real_)
  sdv <- pmax(sqrt(pmax(cs2 / pmax(k, 1) - mu^2, 0)), 0.3 * mu)
  ok <- k >= min_history
  z <- ifelse(ok, (amt - mu) / sdv, 0)
  z[is.na(z)] <- 0
  z <- clip(z, -3, 10)

  lt <- as.POSIXlt(s$transaction_timestamp, tz = "UTC")
  hour <- lt$hour + lt$min / 60
  ang <- 2 * pi * hour / 24
  sx <- cos(ang)
  sy <- sin(ang)
  px <- grp_cumsum(sx, g) - sx
  py <- grp_cumsum(sy, g) - sy
  mang <- atan2(py, px)
  hour_dev <- ifelse(ok, abs(((ang - mang + pi) %% (2 * pi)) - pi) / pi, 0)
  hour_dev[is.na(hour_dev)] <- 0

  newness <- function(v) {
    as.integer(!duplicated(paste(g, v, sep = "\r")) & ok)
  }
  vel <- as.integer(s$txn_count_5min >= 3) + as.integer(s$txn_count_1min >= 2)
  geo_jump <- as.integer(s$distance_from_last_txn_km > 500 &
                           s$time_since_last_txn_sec < 3600)
  new_mc <- newness(s$merchant_country)
  cvv_dev <- as.integer(s$cvv_result != "match") +
    as.integer(s$cvv_fail_count_24h >= 2)
  dev_dev <- s$is_new_device + s$device_country_mismatch
  ratio30 <- clip(amt / (s$avg_txn_amount_30d + 1), 0, 10)

  out <- data.frame(
    amount = clip(z, 0, 6) / 6,
    ratio = ratio30 / 10,
    velocity = clip(vel, 0, 3) / 3,
    device = clip(dev_dev, 0, 2) / 2,
    geo = pmax(s$cross_border_flag, new_mc, geo_jump),
    cvv = clip(cvv_dev, 0, 2) / 2,
    history_n = k, amount_z = z, hour_dev = hour_dev,
    new_channel = newness(s$channel), new_entry = newness(s$entry_mode),
    new_merchant = newness(s$merchant_id),
    new_mcc = newness(s$merchant_category_code), new_mcountry = new_mc
  )
  inv <- integer(n)
  inv[o] <- seq_len(n)
  out <- out[inv, , drop = FALSE]
  rownames(out) <- NULL
  out
}

DEV_COMPONENTS <- c("amount", "ratio", "velocity", "device", "geo", "cvv")

#' Score transactions against card baselines
#'
#' Returns a 0 to 100 deviation score for every transaction: the weighted mean
#' of the six components of \code{\link{deviation_features}}, times 100.
#'
#' @inheritParams deviation_features
#' @param weights Component weights from \code{\link{deviation_weights}}.
#' @return A numeric vector in the row order of \code{transactions}.
#' @seealso \code{\link{explain_deviation}}, \code{\link{score_transaction}}
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' s <- score_deviation(d$transactions)
#' summary(s)
#' roc_auc(s, d$transactions$is_fraud)
#' @export
score_deviation <- function(transactions, weights = deviation_weights(),
                            min_history = 5L) {
  f <- deviation_features(transactions, min_history = min_history)
  w <- unclass(weights)
  if (!all(DEV_COMPONENTS %in% names(w))) {
    stop("`weights` must name: ", paste(DEV_COMPONENTS, collapse = ", "),
         call. = FALSE)
  }
  as.vector(100 * as.matrix(f[, DEV_COMPONENTS]) %*% w[DEV_COMPONENTS])
}

#' Explain a deviation score
#'
#' Splits each score into the points contributed by the six components.
#'
#' @inheritParams score_deviation
#' @param rows Rows of \code{transactions} to explain. Default: all rows.
#' @return A data frame with one column per component (points, summing to the
#'   score) and a \code{score} column.
#' @examples
#' d <- fraudora_example(n_cards = 30)
#' s <- score_deviation(d$transactions)
#' top <- order(s, decreasing = TRUE)[1:3]
#' explain_deviation(d$transactions, rows = top)
#' @export
explain_deviation <- function(transactions, weights = deviation_weights(),
                              min_history = 5L, rows = NULL) {
  f <- deviation_features(transactions, min_history = min_history)
  w <- unclass(weights)[DEV_COMPONENTS]
  pts <- sweep(as.matrix(f[, DEV_COMPONENTS]), 2, 100 * w, `*`)
  out <- as.data.frame(pts)
  out$score <- rowSums(pts)
  if (!is.null(rows)) out <- out[rows, , drop = FALSE]
  out
}

#' AUC of each deviation component
#'
#' Shows which signals carry information on their own. Components near 0.5 add
#' little. The diagnostics (\code{hour_dev}, \code{new_channel} and so on) are
#' included so that signals that do \emph{not} help are visible too.
#'
#' @param features Result of \code{\link{deviation_features}}.
#' @param y Binary fraud label in the same row order.
#' @return A named numeric vector of AUC values, highest first.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' f <- deviation_features(d$transactions)
#' component_auc(f, d$transactions$is_fraud)
#' @export
component_auc <- function(features, y) {
  cols <- c(DEV_COMPONENTS, "hour_dev", "new_channel", "new_entry",
            "new_merchant", "new_mcc", "new_mcountry")
  cols <- intersect(cols, names(features))
  a <- vapply(cols, function(cn) roc_auc(features[[cn]], y), numeric(1))
  sort(a, decreasing = TRUE)
}

#' Score live transactions against card history
#'
#' Real-time scoring of one or several new transactions. The new rows are
#' appended to the card's earlier history and scored with exactly the same code
#' as batch scoring, so the live and the batch score agree.
#'
#' @param new A data frame with the new transaction(s). It needs the same
#'   columns as the history. \code{transaction_id} and
#'   \code{transaction_timestamp} are required; if \code{transaction_id} is
#'   missing it is generated.
#' @param history Earlier transactions (any cards; only the cards in \code{new}
#'   are used).
#' @param weights Component weights from \code{\link{deviation_weights}}.
#' @param review,decline Scores at which a transaction goes to review or is
#'   declined.
#' @param min_history Earlier transactions needed for history-based
#'   components.
#' @return A data frame with one row per new transaction: \code{score},
#'   \code{decision} (\code{"APPROVE"}, \code{"REVIEW"} or \code{"DECLINE"}),
#'   \code{history_n} (earlier transactions of the card) and \code{reasons} (the
#'   largest contributing components).
#' @seealso \code{\link{score_deviation}}
#' @examples
#' d <- fraudora_example(n_cards = 30)
#' tx <- d$transactions
#' newest <- tx[nrow(tx), ]
#' hist <- tx[-nrow(tx), ]
#' score_transaction(newest, hist)
#' @export
score_transaction <- function(new, history, weights = deviation_weights(),
                              review = 30, decline = 50, min_history = 5L) {
  new <- as.data.frame(new, stringsAsFactors = FALSE)
  history <- as.data.frame(history, stringsAsFactors = FALSE)
  require_cols(new, c("card_id", "transaction_timestamp"), "new")
  if (!"transaction_id" %in% names(new)) {
    top <- if (nrow(history) && is.numeric(history$transaction_id))
      max(history$transaction_id, na.rm = TRUE) else NA
    new$transaction_id <- if (is.na(top)) paste0("NEW", seq_len(nrow(new))) else
      top + seq_len(nrow(new))
  }
  if (!is.numeric(new$transaction_id) || !is.numeric(history$transaction_id)) {
    new$transaction_id <- as.character(new$transaction_id)
    history$transaction_id <- as.character(history$transaction_id)
  }
  history <- history[history$card_id %in% new$card_id, , drop = FALSE]
  cols <- intersect(names(new), names(history))
  if (!all(c(TX_REQUIRED, TX_DEVIATION) %in% cols)) {
    stop("`new` and `history` must share the deviation columns: ",
         paste(setdiff(c(TX_REQUIRED, TX_DEVIATION), cols), collapse = ", "),
         call. = FALSE)
  }
  new$transaction_timestamp <- parse_timestamp(new$transaction_timestamp)
  history$transaction_timestamp <- parse_timestamp(history$transaction_timestamp)
  all_tx <- rbind(
    cbind(history[, cols, drop = FALSE], .is_new = FALSE),
    cbind(new[, cols, drop = FALSE], .is_new = TRUE)
  )
  f <- deviation_features(all_tx[, setdiff(names(all_tx), ".is_new")],
                          min_history = min_history)
  w <- unclass(weights)[DEV_COMPONENTS]
  pts <- sweep(as.matrix(f[, DEV_COMPONENTS]), 2, 100 * w, `*`)
  score <- rowSums(pts)
  sel <- which(all_tx$.is_new)
  reasons <- vapply(sel, function(i) {
    p <- pts[i, ]
    p <- sort(p[p > 0.5], decreasing = TRUE)
    if (!length(p)) "no unusual signal" else
      paste(sprintf("%s (+%.0f)", names(p)[seq_len(min(3, length(p)))],
                    p[seq_len(min(3, length(p)))]), collapse = ", ")
  }, character(1))
  out <- data.frame(
    transaction_id = all_tx$transaction_id[sel], card_id = all_tx$card_id[sel],
    score = score[sel],
    decision = ifelse(score[sel] >= decline, "DECLINE",
                      ifelse(score[sel] >= review, "REVIEW", "APPROVE")),
    history_n = f$history_n[sel], reasons = reasons,
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out
}
