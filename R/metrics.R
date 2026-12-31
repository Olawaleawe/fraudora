#' Evaluation metrics for fraud and risk scores
#'
#' Rank-based metrics that need only a numeric score and a 0/1 label. Higher
#' scores must mean higher risk.
#'
#' @param score Numeric risk scores.
#' @param y Binary outcome (1 = fraud or bad outcome, 0 = good).
#' @return \code{roc_auc} returns the area under the ROC curve (the probability
#'   that a random bad case outscores a random good case, ties counted as half).
#'   \code{average_precision} returns the area under the precision-recall
#'   curve using the step-wise definition. Both return \code{NA} when only one
#'   class is present.
#' @examples
#' set.seed(1)
#' y <- rbinom(500, 1, 0.1)
#' s <- rnorm(500) + 1.5 * y
#' roc_auc(s, y)
#' average_precision(s, y)
#' @name metrics
NULL

#' @rdname metrics
#' @export
roc_auc <- function(score, y) {
  y <- as.integer(y)
  ok <- !is.na(score) & !is.na(y)
  score <- score[ok]
  y <- y[ok]
  n1 <- sum(y == 1L)
  n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  r <- rank(score, ties.method = "average")
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' @rdname metrics
#' @export
average_precision <- function(score, y) {
  y <- as.integer(y)
  ok <- !is.na(score) & !is.na(y)
  score <- score[ok]
  y <- y[ok]
  n1 <- sum(y == 1L)
  if (n1 == 0L || n1 == length(y)) return(NA_real_)
  o <- order(score, decreasing = TRUE)
  y <- y[o]
  score <- score[o]
  tp <- cumsum(y)
  prec <- tp / seq_along(y)
  rec <- tp / n1
  last <- c(diff(score) != 0, TRUE)
  prec <- prec[last]
  rec <- rec[last]
  sum(diff(c(0, rec)) * prec)
}

#' ROC and precision-recall curves
#'
#' @inheritParams metrics
#' @return A data frame. \code{roc_curve} has columns \code{threshold},
#'   \code{fpr} and \code{tpr}. \code{pr_curve} has \code{threshold},
#'   \code{recall} and \code{precision}.
#' @examples
#' set.seed(2)
#' y <- rbinom(300, 1, 0.1)
#' s <- rnorm(300) + y
#' head(roc_curve(s, y))
#' head(pr_curve(s, y))
#' @export
roc_curve <- function(score, y) {
  y <- as.integer(y)
  ok <- !is.na(score) & !is.na(y)
  score <- score[ok]
  y <- y[ok]
  o <- order(score, decreasing = TRUE)
  y <- y[o]
  score <- score[o]
  last <- c(diff(score) != 0, TRUE)
  tp <- cumsum(y)[last]
  fp <- cumsum(1L - y)[last]
  data.frame(
    threshold = c(Inf, score[last]),
    fpr = c(0, fp / max(sum(y == 0L), 1)),
    tpr = c(0, tp / max(sum(y == 1L), 1))
  )
}

#' @rdname roc_curve
#' @export
pr_curve <- function(score, y) {
  y <- as.integer(y)
  ok <- !is.na(score) & !is.na(y)
  score <- score[ok]
  y <- y[ok]
  o <- order(score, decreasing = TRUE)
  y <- y[o]
  score <- score[o]
  last <- c(diff(score) != 0, TRUE)
  tp <- cumsum(y)[last]
  n <- seq_along(y)[last]
  data.frame(
    threshold = score[last],
    recall = tp / max(sum(y == 1L), 1),
    precision = tp / n
  )
}

#' Precision, recall and workload at a set of thresholds
#'
#' For each threshold the table reports how many cases would be flagged, what
#' share of all cases that is, how many flagged cases are truly bad
#' (precision) and how many of all bad cases are caught (recall).
#'
#' @inheritParams metrics
#' @param thresholds Score thresholds. A case is flagged when its score is at
#'   least the threshold.
#' @return A data frame of class \code{fraudora_thresholds}.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' s <- score_deviation(d$transactions)
#' threshold_table(s, d$transactions$is_fraud)
#' @export
threshold_table <- function(score, y, thresholds = c(10, 20, 30, 40, 50, 60)) {
  y <- as.integer(y)
  n1 <- sum(y == 1L, na.rm = TRUE)
  rows <- lapply(thresholds, function(t) {
    f <- !is.na(score) & score >= t
    tp <- sum(f & y == 1L, na.rm = TRUE)
    data.frame(
      threshold = t,
      flagged = sum(f),
      flagged_share = mean(f),
      precision = if (sum(f)) tp / sum(f) else NA_real_,
      recall = if (n1) tp / n1 else NA_real_
    )
  })
  out <- do.call(rbind, rows)
  class(out) <- c("fraudora_thresholds", "data.frame")
  out
}

#' @export
print.fraudora_thresholds <- function(x, digits = 3, ...) {
  y <- as.data.frame(x)
  y$flagged_share <- fmt_pct(y$flagged_share)
  y$precision <- fmt_pct(y$precision)
  y$recall <- fmt_pct(y$recall)
  print(y, row.names = FALSE, digits = digits, ...)
  invisible(x)
}

#' Fraud rate by score band
#'
#' @inheritParams metrics
#' @param breaks Band edges. The last edge should exceed the largest score.
#' @return A data frame with one row per band: \code{band}, \code{n},
#'   \code{bad} and \code{rate}.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' s <- score_deviation(d$transactions)
#' score_bands(s, d$transactions$is_fraud)
#' @export
score_bands <- function(score, y, breaks = c(0, 10, 20, 30, 40, 60, 101)) {
  band <- cut(score, breaks = breaks, right = FALSE, include.lowest = TRUE)
  labs <- levels(band)
  n <- as.vector(table(band))
  bad <- as.vector(tapply(as.integer(y), band, sum, na.rm = TRUE))
  bad[is.na(bad)] <- 0
  data.frame(band = labs, n = n, bad = bad,
             rate = ifelse(n > 0, bad / n, NA_real_))
}

#' Lift table by score decile
#'
#' @inheritParams metrics
#' @param n_bins Number of equal-sized groups, highest scores first.
#' @return A data frame with the group, size, number of bad cases, bad rate,
#'   lift over the overall rate and cumulative recall.
#' @examples
#' set.seed(3)
#' y <- rbinom(1000, 1, 0.05)
#' lift_table(rnorm(1000) + 2 * y, y)
#' @export
lift_table <- function(score, y, n_bins = 10) {
  y <- as.integer(y)
  o <- order(score, decreasing = TRUE)
  y <- y[o]
  grp <- ceiling(seq_along(y) / (length(y) / n_bins))
  grp <- pmin(grp, n_bins)
  n <- as.vector(table(grp))
  bad <- as.vector(tapply(y, grp, sum))
  overall <- mean(y)
  data.frame(
    group = seq_len(n_bins), n = n, bad = bad, rate = bad / n,
    lift = (bad / n) / overall, cum_recall = cumsum(bad) / max(sum(y), 1)
  )
}

#' Pick a score threshold by expected cost
#'
#' A flagged transaction is sent to review and costs \code{review_cost}. A
#' transaction that is not flagged but is fraudulent costs its amount times
#' \code{loss_rate}. The best threshold minimises the total.
#'
#' @inheritParams metrics
#' @param amount Transaction amounts in the same currency as the costs.
#' @param review_cost Cost of one manual review.
#' @param loss_rate Share of a missed fraudulent amount that is lost.
#' @param thresholds Candidate thresholds. Defaults to every integer from 0
#'   to 100.
#' @return A list of class \code{fraudora_cost} with \code{best} (the chosen
#'   threshold), \code{table} (cost at every threshold) and
#'   \code{baseline_cost} (cost when nothing is flagged).
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' tx <- d$transactions
#' s <- score_deviation(tx)
#' cost_threshold(s, tx$is_fraud, tx$transaction_amount, review_cost = 5)
#' @export
cost_threshold <- function(score, y, amount, review_cost = 5, loss_rate = 1,
                           thresholds = 0:100) {
  y <- as.integer(y)
  loss <- amount * loss_rate
  cost <- vapply(thresholds, function(t) {
    f <- score >= t
    sum(loss[!f & y == 1L]) + review_cost * sum(f)
  }, numeric(1))
  tab <- data.frame(threshold = thresholds, cost = cost)
  out <- list(
    best = thresholds[which.min(cost)],
    best_cost = min(cost),
    baseline_cost = sum(loss[y == 1L]),
    table = tab
  )
  class(out) <- "fraudora_cost"
  out
}

#' @export
print.fraudora_cost <- function(x, ...) {
  cat("<fraudora_cost>\n")
  cat("  best threshold      :", x$best, "\n")
  cat("  cost at best        :", format(round(x$best_cost), big.mark = ","), "\n")
  cat("  cost if none flagged:", format(round(x$baseline_cost), big.mark = ","), "\n")
  cat("  saving              :",
      fmt_pct(1 - x$best_cost / max(x$baseline_cost, 1e-9)), "\n")
  invisible(x)
}

#' Summarise a score against labels at one threshold
#'
#' @inheritParams metrics
#' @param threshold Flag threshold.
#' @return A named list with \code{n}, \code{bad}, \code{auc}, \code{ap},
#'   \code{flagged_share}, \code{precision}, \code{recall} and \code{f1}.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' evaluate_scores(score_deviation(d$transactions), d$transactions$is_fraud)
#' @export
evaluate_scores <- function(score, y, threshold = 30) {
  f <- !is.na(score) & score >= threshold
  y <- as.integer(y)
  tp <- sum(f & y == 1L, na.rm = TRUE)
  prec <- if (sum(f)) tp / sum(f) else NA_real_
  rec <- tp / max(sum(y == 1L, na.rm = TRUE), 1)
  list(
    n = length(y), bad = sum(y == 1L, na.rm = TRUE),
    auc = roc_auc(score, y), ap = average_precision(score, y),
    threshold = threshold, flagged_share = mean(f),
    precision = prec, recall = rec,
    f1 = if (is.na(prec) || prec + rec == 0) NA_real_ else
      2 * prec * rec / (prec + rec)
  )
}
