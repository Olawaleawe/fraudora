fr_cols <- c(blue = "#2F6DB5", red = "#C0392B", green = "#2E8B57",
             grey = "#7F8C8D", amber = "#D68910")

ACTION_COLS <- c(STANDARD = "#2E8B57", ENHANCED = "#D4AC0D", RESERVE = "#E67E22",
                 HOLD = "#C0392B", BLOCK = "#4A235A")

#' Plot ROC curves
#'
#' @param scores A numeric score vector, or a named list of score vectors to
#'   compare on the same axes.
#' @param y Binary labels.
#' @param main Plot title.
#' @param ... Passed to \code{\link[graphics]{plot}}.
#' @return Invisibly, the AUC of each score.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' s <- score_deviation(d$transactions)
#' plot_roc(list(deviation = s), d$transactions$is_fraud)
#' @export
plot_roc <- function(scores, y, main = "ROC curve", ...) {
  if (!is.list(scores)) scores <- list(score = scores)
  cols <- rep(unname(fr_cols[c("blue", "red", "green", "amber", "grey")]),
              length.out = length(scores))
  graphics::plot(c(0, 1), c(0, 1), type = "n", xlab = "False positive rate",
                 ylab = "True positive rate", main = main, ...)
  graphics::abline(0, 1, lty = 2, col = "grey60")
  aucs <- numeric(length(scores))
  for (i in seq_along(scores)) {
    rc <- roc_curve(scores[[i]], y)
    graphics::lines(rc$fpr, rc$tpr, col = cols[i], lwd = 2)
    aucs[i] <- roc_auc(scores[[i]], y)
  }
  nm <- names(scores)
  if (is.null(nm)) nm <- paste("score", seq_along(scores))
  graphics::legend("bottomright", bty = "n", col = cols, lwd = 2,
                   legend = sprintf("%s (AUC %.3f)", nm, aucs))
  invisible(setNames(aucs, nm))
}

#' Plot the fraud rate by score band
#'
#' @param score Numeric scores.
#' @param y Binary labels.
#' @param breaks Band edges, see \code{\link{score_bands}}.
#' @param main Plot title.
#' @return Invisibly, the band table.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' plot_deviation_bands(score_deviation(d$transactions), d$transactions$is_fraud)
#' @export
plot_deviation_bands <- function(score, y, breaks = c(0, 10, 20, 30, 40, 60, 101),
                                 main = "Fraud rate by deviation score") {
  b <- score_bands(score, y, breaks)
  bp <- graphics::barplot(100 * b$rate, names.arg = b$band,
                          col = ifelse(breaks[-length(breaks)] >= 30,
                                       fr_cols[["red"]], fr_cols[["blue"]]),
                          ylim = c(0, max(100 * b$rate, na.rm = TRUE) * 1.2 + 1),
                          xlab = "Deviation score band", ylab = "Fraud rate (%)",
                          main = main, border = NA)
  graphics::text(bp, 100 * b$rate, labels = paste0("n=", b$n), pos = 3, cex = .7)
  invisible(b)
}

#' Plot the signal carried by each deviation component
#'
#' @param features Result of \code{\link{deviation_features}}.
#' @param y Binary labels.
#' @param main Plot title.
#' @return Invisibly, the AUC values.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' f <- deviation_features(d$transactions)
#' plot_component_auc(f, d$transactions$is_fraud)
#' @export
plot_component_auc <- function(features, y, main = "Signal in each component") {
  a <- component_auc(features, y)
  a <- rev(sort(a))
  op <- graphics::par(mar = c(4, 8, 3, 1))
  on.exit(graphics::par(op))
  graphics::barplot(a - 0.5, horiz = TRUE, las = 1, offset = 0.5,
                    names.arg = names(a), xlim = c(0.4, max(0.9, max(a) + .02)),
                    col = ifelse(names(a) %in% DEV_COMPONENTS, fr_cols[["blue"]],
                                 fr_cols[["grey"]]),
                    xlab = "AUC of the component alone", main = main,
                    border = NA)
  graphics::abline(v = 0.5, lty = 2, col = "grey40")
  invisible(a)
}

#' Plot merchant actions
#'
#' @param x A \code{\link{merchant_lifecycle}} result.
#' @param main Plot title.
#' @return Invisibly, the counts.
#' @examples
#' lc <- merchant_lifecycle(fraudora_example(n_cards = 60))
#' plot_actions(lc)
#' @export
plot_actions <- function(x, main = "Merchant actions") {
  tb <- table(x$merchants$action)
  bp <- graphics::barplot(as.vector(tb), names.arg = names(tb),
                          col = ACTION_COLS[names(tb)], border = NA,
                          main = main, ylab = "Merchants",
                          ylim = c(0, max(tb) * 1.15))
  graphics::text(bp, as.vector(tb), labels = as.vector(tb), pos = 3, cex = .8)
  invisible(tb)
}

#' Plot onboarding score against live drift
#'
#' Merchants in the top-right were risky at onboarding and are drifting now.
#' Merchants far above the dashed line but with a low onboarding score were
#' approved cleanly and changed afterwards, which is the case onboarding
#' checks cannot catch.
#'
#' @param x A \code{\link{merchant_lifecycle}} result.
#' @param main Plot title.
#' @return Invisibly, the number of alerting merchants.
#' @examples
#' lc <- merchant_lifecycle(fraudora_example(n_cards = 80))
#' plot_drift(lc)
#' @export
plot_drift <- function(x, main = "Onboarding score vs live drift") {
  m <- x$merchants
  graphics::plot(m$onboarding_score, m$drift, pch = 19, cex = .6,
                 col = grDevices::adjustcolor(ACTION_COLS[as.character(m$action)], .6),
                 xlab = "Onboarding policy score", ylab = "Drift index",
                 main = main)
  cut <- attr(x$drift, "cutoff")
  if (!is.null(cut)) graphics::abline(h = cut, lty = 2, col = "grey40")
  graphics::legend("topright", bty = "n", pch = 19, cex = .7,
                   col = ACTION_COLS[ACTION_LEVELS], legend = ACTION_LEVELS)
  invisible(sum(m$drift_alert, na.rm = TRUE))
}

#' Plot the integration test
#'
#' @param x A \code{\link{integration_test}} result.
#' @param main Plot title.
#' @return Invisibly, \code{x}.
#' @examples
#' \donttest{
#' it <- integration_test(fraudora_example(n_cards = 100), with = "deviation",
#'                        k = 3, method = "ridge")
#' plot_integration(it)
#' }
#' @export
plot_integration <- function(x, main = "Does the signal improve the model?") {
  lo <- min(x$auc) - 0.02
  hi <- max(x$auc) + 0.02
  op <- graphics::par(mar = c(4, 4, 3, 1))
  on.exit(graphics::par(op))
  bp <- graphics::barplot(x$auc - lo, names.arg = gsub(" ", "\n", x$model),
                          offset = lo, ylim = c(lo, hi), cex.names = .7,
                          col = ifelse(seq_len(nrow(x)) == 1, fr_cols[["blue"]],
                                       ifelse(x$delta_auc > 0.002, fr_cols[["green"]],
                                              fr_cols[["grey"]])),
                          ylab = "ROC AUC (merchant-grouped CV)", main = main,
                          border = NA, xpd = FALSE)
  graphics::text(bp, x$auc, labels = sprintf("%.3f", x$auc), pos = 3, cex = .8)
  invisible(x)
}

#' Plot a lifecycle run
#'
#' Four panels: merchant actions, onboarding against drift, the composite score
#' distribution with action thresholds, and (when labels exist) the fraud rate
#' by deviation band.
#'
#' @param x A \code{\link{merchant_lifecycle}} result.
#' @param ... Unused.
#' @return Invisibly, \code{x}.
#' @export
plot.fraudora_lifecycle <- function(x, ...) {
  op <- graphics::par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
  on.exit(graphics::par(op))
  plot_actions(x)
  plot_drift(x)
  m <- x$merchants
  graphics::hist(m$composite, breaks = 30, col = fr_cols[["blue"]],
                 border = "white", main = "Composite merchant score",
                 xlab = "Composite score (0 to 100)")
  th <- x$params$thresholds
  graphics::abline(v = th, lty = 2, col = c("#D4AC0D", "#E67E22", "#C0392B"))
  if (!is.null(x$validation$deviation_auc) && !is.null(x$profile$fraud_rate)) {
    graphics::plot(x$profile$flag_share, x$profile$fraud_rate, pch = 19,
                   cex = .6, col = grDevices::adjustcolor(fr_cols[["blue"]], .5),
                   xlab = "Share of transactions flagged",
                   ylab = "Merchant fraud rate",
                   main = "Flagged share vs fraud rate")
  } else {
    graphics::hist(x$deviation, breaks = 40, col = fr_cols[["grey"]],
                   border = "white", main = "Deviation scores",
                   xlab = "Deviation score")
  }
  invisible(x)
}
