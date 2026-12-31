TX_BASE <- c("transaction_amount", "txn_count_1min", "txn_count_5min",
             "avg_txn_amount_30d", "max_txn_amount_90d", "is_new_merchant",
             "cross_border_flag", "distance_from_last_txn_km",
             "time_since_last_txn_sec", "is_new_device",
             "device_country_mismatch", "cvv_fail_count_24h", "card_age_days",
             "account_age_days", "historical_fraud_flag")

tx_design <- function(tx, extra = NULL) {
  cols <- intersect(TX_BASE, names(tx))
  X <- as.data.frame(lapply(tx[, cols, drop = FALSE], as.numeric))
  if ("channel" %in% names(tx)) {
    X$ch_ecom <- as.numeric(tx$channel == "ECOM")
    X$ch_atm <- as.numeric(tx$channel == "ATM")
  }
  if ("entry_mode" %in% names(tx)) {
    X$em_manual <- as.numeric(tx$entry_mode == "manual")
    X$em_swipe <- as.numeric(tx$entry_mode == "swipe")
    X$em_contactless <- as.numeric(tx$entry_mode == "contactless")
  }
  if ("cvv_result" %in% names(tx)) {
    X$cvv_mismatch <- as.numeric(tx$cvv_result != "match")
  }
  if (!is.null(extra)) {
    for (nm in names(extra)) X[[nm]] <- as.numeric(extra[[nm]])
  }
  for (nm in names(X)) {
    x <- X[[nm]]
    if (anyNA(x)) X[[nm]][is.na(x)] <- stats::median(x, na.rm = TRUE)
  }
  X
}

ridge_fit <- function(X, y, lambda = 1) {
  X <- as.matrix(X)
  mu <- colMeans(X)
  sdv <- apply(X, 2, stats::sd)
  sdv[sdv == 0] <- 1
  Xs <- sweep(sweep(X, 2, mu), 2, sdv, "/")
  list(center = mu, scale = sdv, beta = ridge_logit(Xs, y, lambda))
}

ridge_predict <- function(fit, X) {
  X <- as.matrix(X)[, names(fit$center), drop = FALSE]
  Xs <- sweep(sweep(X, 2, fit$center), 2, fit$scale, "/")
  as.vector(plogis(drop(cbind(1, Xs) %*% fit$beta)))
}

#' Transaction fraud model
#'
#' A supervised model on transaction features, optionally with extra columns
#' such as a deviation score or a merchant chargeback-risk score. Use it to
#' test whether a new signal adds anything (see \code{\link{integration_test}}).
#'
#' @param transactions Transactions with \code{is_fraud}.
#' @param extra Optional data frame of extra numeric columns, one row per
#'   transaction.
#' @param method \code{"ranger"} (random forest, needs the \pkg{ranger}
#'   package) or \code{"ridge"} (base R logistic regression).
#' @param num_trees Number of trees (ranger).
#' @param lambda Ridge penalty.
#' @param seed Random seed.
#' @return An object of class \code{fraudora_tx_model}.
#' @examples
#' d <- fraudora_example(n_cards = 40)
#' m <- fit_transaction_model(d$transactions, method = "ridge")
#' p <- predict(m, d$transactions)
#' roc_auc(p, d$transactions$is_fraud)
#' @export
fit_transaction_model <- function(transactions, extra = NULL,
                                  method = c("ranger", "ridge"),
                                  num_trees = 200, lambda = 1, seed = 1) {
  method <- match.arg(method)
  tx <- check_transactions(transactions)
  require_cols(tx, "is_fraud", "transactions")
  X <- tx_design(tx, extra)
  y <- as.integer(tx$is_fraud)
  obj <- list(method = method, columns = names(X),
              medians = vapply(X, stats::median, numeric(1)))
  if (method == "ranger") {
    if (!requireNamespace("ranger", quietly = TRUE)) {
      stop("method = \"ranger\" needs the 'ranger' package. ",
           "Use method = \"ridge\" or install ranger.", call. = FALSE)
    }
    d <- X
    d$.y <- factor(y, c(0, 1))
    obj$fit <- ranger::ranger(.y ~ ., data = d, num.trees = num_trees,
                              probability = TRUE, min.node.size = 20,
                              seed = seed, num.threads = 2)
  } else {
    obj$fit <- ridge_fit(X, y, lambda)
  }
  class(obj) <- "fraudora_tx_model"
  obj
}

#' @export
print.fraudora_tx_model <- function(x, ...) {
  cat("<fraudora_tx_model>", x$method, "|", length(x$columns), "features\n")
  invisible(x)
}

#' Predict fraud probability for transactions
#'
#' @param object A \code{\link{fit_transaction_model}} fit.
#' @param newdata Transactions.
#' @param extra Extra columns, as used when fitting.
#' @param ... Unused.
#' @return Fraud probabilities.
#' @export
predict.fraudora_tx_model <- function(object, newdata, extra = NULL, ...) {
  X <- tx_design(check_transactions(newdata), extra)
  for (nm in setdiff(object$columns, names(X))) X[[nm]] <- object$medians[[nm]]
  X <- X[, object$columns, drop = FALSE]
  if (object$method == "ranger") {
    stats::predict(object$fit, data = X)$predictions[, "1"]
  } else {
    ridge_predict(object$fit, X)
  }
}

#' Assign groups to cross-validation folds
#'
#' Whole groups (for example merchants) go to the same fold, so a model is
#' always evaluated on merchants it has never seen.
#'
#' @param groups A vector of group labels, one per row.
#' @param k Number of folds.
#' @param seed Random seed.
#' @return An integer vector of folds (1 to \code{k}), one per row.
#' @examples
#' f <- grouped_folds(fraud_transactions$merchant_id[1:1000], k = 5)
#' table(f)
#' @export
grouped_folds <- function(groups, k = 5, seed = 1) {
  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  u <- unique(groups)
  f <- sample(rep_len(seq_len(k), length(u)))
  f[match(groups, u)]
}

#' Does a merchant-level signal improve the transaction model?
#'
#' Fits the same transaction model with and without extra signals and compares
#' them under merchant-grouped cross-validation, so every test fold contains
#' only merchants unseen in training. The differences are paired by fold, which
#' shows how consistent an improvement is.
#'
#' The signals tested are the card deviation score (\code{"deviation"}), the
#' out-of-fold chargeback-risk score (\code{"chargeback"}), the raw
#' onboarding facts (\code{"kyb"}) and the onboarding policy score
#' (\code{"policy"}).
#'
#' @param data A \code{\link{fraudora_data}} object with merchants and
#'   \code{is_fraud}.
#' @param with Which signals to add, one at a time.
#' @param k Number of folds.
#' @param method \code{"ranger"} or \code{"ridge"}.
#' @param num_trees Trees for ranger.
#' @param seed Random seed.
#' @return A data frame of class \code{fraudora_integration}: one row per model
#'   with \code{auc}, \code{ap}, \code{auc_sd}, \code{delta_auc} (paired
#'   difference from the base model), \code{delta_sd} and
#'   \code{folds_better}. Per-fold results are in the \code{"folds"} attribute.
#' @examples
#' \donttest{
#' d <- fraudora_example(n_cards = 120)
#' integration_test(d, with = "deviation", k = 3, method = "ridge")
#' }
#' @export
integration_test <- function(data, with = c("deviation", "chargeback", "kyb",
                                            "policy"),
                             k = 5, method = c("ranger", "ridge"),
                             num_trees = 150, seed = 1) {
  with <- match.arg(with, several.ok = TRUE)
  method <- match.arg(method)
  if (!inherits(data, "fraudora_data")) {
    stop("`data` must be a fraudora_data object.", call. = FALSE)
  }
  tx <- data$transactions
  mer <- data$merchants
  require_cols(tx, "is_fraud", "transactions")
  if (method == "ranger" && !requireNamespace("ranger", quietly = TRUE)) {
    message("ranger is not installed; using method = \"ridge\".")
    method <- "ridge"
  }
  sets <- list(`Transaction features` = NULL)
  mi <- if (!is.null(mer)) match(tx$merchant_id, mer$merchant_id) else NULL
  if ("deviation" %in% with) {
    sets[["+ deviation score"]] <- data.frame(deviation = score_deviation(tx))
  }
  if ("chargeback" %in% with && !is.null(mer) && "chargeback_ratio" %in% names(mer)) {
    cb <- cv_chargeback_model(mer, seed = seed)
    sets[["+ chargeback-risk score"]] <- data.frame(
      chargeback_risk = unname(cb$oof[mer$merchant_id])[mi])
  }
  if ("kyb" %in% with && !is.null(mer)) {
    kc <- intersect(setdiff(KYB_FEATURES, c("mcc", "country", "status")),
                    names(mer))
    ex <- mer[mi, kc, drop = FALSE]
    if ("status" %in% names(mer)) {
      ex$status_code <- as.integer(factor(mer$status))[mi]
    }
    rownames(ex) <- NULL
    sets[["+ onboarding facts"]] <- ex
  }
  if ("policy" %in% with && !is.null(mer)) {
    ob <- score_onboarding(mer)
    sets[["+ onboarding policy score"]] <- data.frame(
      policy = ob$score[match(tx$merchant_id, ob$merchant_id)])
  }
  fold <- grouped_folds(tx$merchant_id, k, seed)
  res <- lapply(names(sets), function(nm) {
    ex <- sets[[nm]]
    a <- numeric(k)
    p <- numeric(k)
    for (f in seq_len(k)) {
      tr <- fold != f
      fit <- fit_transaction_model(
        tx[tr, ], extra = if (is.null(ex)) NULL else ex[tr, , drop = FALSE],
        method = method, num_trees = num_trees, seed = seed)
      pr <- predict(fit, tx[!tr, ],
                    extra = if (is.null(ex)) NULL else ex[!tr, , drop = FALSE])
      a[f] <- roc_auc(pr, tx$is_fraud[!tr])
      p[f] <- average_precision(pr, tx$is_fraud[!tr])
    }
    data.frame(model = nm, fold = seq_len(k), auc = a, ap = p,
               stringsAsFactors = FALSE)
  })
  folds <- do.call(rbind, res)
  base <- folds$auc[folds$model == names(sets)[1]]
  out <- do.call(rbind, lapply(names(sets), function(nm) {
    a <- folds$auc[folds$model == nm]
    data.frame(
      model = nm, auc = mean(a), ap = mean(folds$ap[folds$model == nm]),
      auc_sd = stats::sd(a), delta_auc = mean(a - base),
      delta_sd = if (nm == names(sets)[1]) NA_real_ else stats::sd(a - base),
      folds_better = if (nm == names(sets)[1]) NA_integer_ else sum(a > base),
      stringsAsFactors = FALSE)
  }))
  attr(out, "folds") <- folds
  attr(out, "k") <- k
  attr(out, "method") <- method
  class(out) <- c("fraudora_integration", "data.frame")
  out
}

#' @export
print.fraudora_integration <- function(x, ...) {
  cat("<fraudora_integration> merchant-grouped ", attr(x, "k"), "-fold CV, ",
      attr(x, "method"), "\n", sep = "")
  y <- as.data.frame(x)
  attr(y, "folds") <- NULL
  for (nm in c("auc", "ap", "auc_sd", "delta_auc", "delta_sd")) {
    y[[nm]] <- round(y[[nm]], 4)
  }
  print(y, row.names = FALSE)
  invisible(x)
}
