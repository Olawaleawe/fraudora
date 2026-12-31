KYB_FEATURES <- c("inc_days", "directors", "dir_verified", "ubo_verified",
                  "pep", "sanctions", "adverse_media", "ownership_change",
                  "address_verified", "bank_match", "website",
                  "website_age_days", "domain_email", "domain_match",
                  "legal_verified", "status", "mcc", "country")
KYB_LOG <- c("inc_days", "website_age_days")

# Design matrix with stored factor levels so that training and prediction agree.
kyb_matrix <- function(m, features, xlevels = NULL) {
  cols <- list()
  new_levels <- list()
  for (f in features) {
    v <- m[[f]]
    if (is.character(v) || is.factor(v)) {
      lev <- if (!is.null(xlevels[[f]])) xlevels[[f]] else sort(unique(as.character(v)))
      new_levels[[f]] <- lev
      for (l in lev[-1]) cols[[paste0(f, "=", l)]] <- as.numeric(as.character(v) == l)
    } else {
      v <- as.numeric(v)
      if (f %in% KYB_LOG) v <- log1p(pmax(v, 0))
      v[is.na(v)] <- NA_real_
      cols[[f]] <- v
    }
  }
  X <- do.call(cbind, cols)
  list(X = X, xlevels = new_levels)
}

# Ridge-penalised logistic regression by iteratively reweighted least squares.
ridge_logit <- function(X, y, lambda = 1, maxit = 100) {
  Z <- cbind(`(Intercept)` = 1, X)
  p <- ncol(Z)
  beta <- rep(0, p)
  pen <- c(0, rep(lambda, p - 1))
  for (it in seq_len(maxit)) {
    eta <- drop(Z %*% beta)
    mu <- plogis(eta)
    w <- pmax(mu * (1 - mu), 1e-6)
    z <- eta + (y - mu) / w
    ZtW <- t(Z * w)
    b <- tryCatch(solve(ZtW %*% Z + diag(pen, p), ZtW %*% z),
                  error = function(e) NULL)
    if (is.null(b)) break
    b <- drop(b)
    if (max(abs(b - beta)) < 1e-8) { beta <- b; break }
    beta <- b
  }
  names(beta) <- colnames(Z)
  beta
}

#' Chargeback risk model from onboarding data
#'
#' Learns which onboarding (know-your-business) facts predict a merchant whose
#' chargeback ratio later exceeds a limit. Two engines are available: a
#' ridge-penalised logistic regression written in base R (default, fast and
#' stable on small merchant tables) and a random forest through the
#' \pkg{ranger} package when it is installed.
#'
#' Numeric company and website ages enter on the log scale. Missing values are
#' replaced by the training median.
#'
#' @param merchants Merchant table with the onboarding columns of
#'   \code{\link{merchants_kyb}} and the outcome column.
#' @param target Name of the chargeback ratio column.
#' @param threshold A merchant is "high chargeback" when the ratio is above this
#'   value.
#' @param method \code{"ridge"} or \code{"ranger"}.
#' @param features Onboarding columns to use. Default: all that are present.
#' @param lambda Ridge penalty (ridge only).
#' @param num_trees Number of trees (ranger only).
#' @param seed Random seed (ranger only).
#' @return An object of class \code{fraudora_cb_model}. Use
#'   \code{\link[=predict.fraudora_cb_model]{predict}} for scores,
#'   \code{\link{cv_chargeback_model}} for honest out-of-fold accuracy and
#'   \code{\link{variable_importance}} for what drives the score.
#' @examples
#' m <- fit_chargeback_model(merchants_kyb)
#' m
#' head(predict(m, merchants_kyb))
#' @export
fit_chargeback_model <- function(merchants, target = "chargeback_ratio",
                                 threshold = 0.02,
                                 method = c("ridge", "ranger"),
                                 features = NULL, lambda = 1, num_trees = 300,
                                 seed = 1) {
  method <- match.arg(method)
  m <- check_merchants(merchants)
  require_cols(m, target, "merchants")
  features <- intersect(if (is.null(features)) KYB_FEATURES else features,
                        names(m))
  if (!length(features)) stop("No onboarding features found.", call. = FALSE)
  y <- as.integer(m[[target]] > threshold)
  if (length(unique(y)) < 2) {
    stop("The outcome has one class only at threshold ", threshold, ".",
         call. = FALSE)
  }
  for (f in features) {
    if (is.numeric(m[[f]])) {
      med <- stats::median(m[[f]], na.rm = TRUE)
      m[[f]][is.na(m[[f]])] <- med
    } else {
      m[[f]][is.na(m[[f]])] <- "unknown"
    }
  }
  kyb <- kyb_matrix(m, features)
  medians <- vapply(features, function(f) {
    if (is.numeric(m[[f]])) stats::median(m[[f]], na.rm = TRUE) else NA_real_
  }, numeric(1))
  obj <- list(method = method, features = features, xlevels = kyb$xlevels,
              threshold = threshold, target = target, prevalence = mean(y),
              medians = medians, n = nrow(m))
  if (method == "ridge") {
    mu <- colMeans(kyb$X)
    sdv <- apply(kyb$X, 2, stats::sd)
    sdv[sdv == 0] <- 1
    Xs <- sweep(sweep(kyb$X, 2, mu), 2, sdv, "/")
    obj$center <- mu
    obj$scale <- sdv
    obj$beta <- ridge_logit(Xs, y, lambda = lambda)
    obj$lambda <- lambda
  } else {
    if (!requireNamespace("ranger", quietly = TRUE)) {
      stop("method = \"ranger\" needs the 'ranger' package.", call. = FALSE)
    }
    d <- as.data.frame(kyb$X)
    names(d) <- make.names(names(d))
    d$.y <- factor(y, levels = c(0, 1))
    obj$colnames <- names(d)[-ncol(d)]
    obj$rf <- ranger::ranger(.y ~ ., data = d, num.trees = num_trees,
                             probability = TRUE, min.node.size = 10,
                             seed = seed, num.threads = 2)
  }
  class(obj) <- "fraudora_cb_model"
  obj
}

#' @export
print.fraudora_cb_model <- function(x, ...) {
  cat("<fraudora_cb_model>", x$method, "\n")
  cat("  outcome: ", x$target, " > ", x$threshold, " (prevalence ",
      fmt_pct(x$prevalence), ", n = ", x$n, ")\n", sep = "")
  cat("  features:", length(x$features), "\n")
  invisible(x)
}

#' Predict chargeback risk
#'
#' @param object A \code{\link{fit_chargeback_model}} fit.
#' @param newdata Merchant table with the onboarding columns.
#' @param ... Unused.
#' @return Probabilities (0 to 1) that each merchant is a high-chargeback
#'   merchant.
#' @export
predict.fraudora_cb_model <- function(object, newdata, ...) {
  m <- as.data.frame(newdata, stringsAsFactors = FALSE)
  for (f in object$features) {
    if (!f %in% names(m)) {
      stop("`newdata` is missing onboarding column: ", f, call. = FALSE)
    }
    if (is.numeric(m[[f]])) {
      m[[f]][is.na(m[[f]])] <- object$medians[[f]]
    } else {
      m[[f]][is.na(m[[f]])] <- "unknown"
    }
  }
  kyb <- kyb_matrix(m, object$features, object$xlevels)
  X <- kyb$X
  # columns for factor levels never seen in training are dropped; missing ones
  # are filled with zero
  need <- if (object$method == "ridge") names(object$center) else
    NULL
  if (object$method == "ridge") {
    miss <- setdiff(need, colnames(X))
    if (length(miss)) {
      X <- cbind(X, matrix(0, nrow(X), length(miss), dimnames = list(NULL, miss)))
    }
    X <- X[, need, drop = FALSE]
    Xs <- sweep(sweep(X, 2, object$center), 2, object$scale, "/")
    as.vector(plogis(drop(cbind(1, Xs) %*% object$beta)))
  } else {
    d <- as.data.frame(X)
    names(d) <- make.names(names(d))
    miss <- setdiff(object$colnames, names(d))
    for (mm in miss) d[[mm]] <- 0
    d <- d[, object$colnames, drop = FALSE]
    stats::predict(object$rf, data = d)$predictions[, "1"]
  }
}

#' Out-of-fold accuracy of the chargeback model
#'
#' Repeated stratified k-fold cross-validation. Every merchant is scored by a
#' model that never saw it, so the scores can be used downstream (for example
#' in \code{\link{merchant_lifecycle}}) without leaking the outcome.
#'
#' @inheritParams fit_chargeback_model
#' @param k Number of folds.
#' @param repeats Number of repeats of the whole procedure.
#' @return A list of class \code{fraudora_cv} with \code{auc} (mean over all
#'   folds and repeats), \code{auc_sd}, \code{auc_folds}, \code{oof} (the
#'   out-of-fold probability of each merchant, averaged over repeats),
#'   \code{oof_auc} and \code{prevalence}.
#' @examples
#' cv <- cv_chargeback_model(merchants_kyb, k = 5, repeats = 1)
#' cv
#' @export
cv_chargeback_model <- function(merchants, target = "chargeback_ratio",
                                threshold = 0.02, method = c("ridge", "ranger"),
                                features = NULL, k = 5, repeats = 1,
                                lambda = 1, num_trees = 300, seed = 1) {
  method <- match.arg(method)
  m <- check_merchants(merchants)
  y <- as.integer(m[[target]] > threshold)
  n <- nrow(m)
  oof <- matrix(NA_real_, n, repeats)
  aucs <- numeric(0)
  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  }, add = TRUE)
  for (r in seq_len(repeats)) {
    set.seed(seed + r - 1)
    fold <- integer(n)
    for (cls in c(0L, 1L)) {
      ix <- which(y == cls)
      fold[ix] <- sample(rep_len(seq_len(k), length(ix)))
    }
    for (f in seq_len(k)) {
      tr <- fold != f
      fit <- fit_chargeback_model(m[tr, , drop = FALSE], target = target,
                                  threshold = threshold, method = method,
                                  features = features, lambda = lambda,
                                  num_trees = num_trees, seed = seed + r)
      p <- predict(fit, m[!tr, , drop = FALSE])
      oof[!tr, r] <- p
      aucs <- c(aucs, roc_auc(p, y[!tr]))
    }
  }
  score <- rowMeans(oof)
  names(score) <- m$merchant_id
  out <- list(auc = mean(aucs), auc_sd = stats::sd(aucs), auc_folds = aucs,
              oof = score, oof_auc = roc_auc(score, y), prevalence = mean(y),
              method = method, k = k, repeats = repeats, threshold = threshold)
  class(out) <- "fraudora_cv"
  out
}

#' @export
print.fraudora_cv <- function(x, ...) {
  cat("<fraudora_cv> ", x$method, ", ", x$k, "-fold x ", x$repeats, "\n", sep = "")
  cat(sprintf("  AUC %.3f (SD %.3f across folds) | prevalence %s\n", x$auc,
              x$auc_sd, fmt_pct(x$prevalence)))
  invisible(x)
}

#' Permutation importance of onboarding features
#'
#' For each feature, the values are shuffled and the drop in AUC is recorded.
#' A large drop means the model relies on that feature.
#'
#' @param model A \code{\link{fit_chargeback_model}} fit.
#' @param merchants The merchant table to evaluate on (it must contain the
#'   outcome column).
#' @param n_repeats Shuffles per feature.
#' @param seed Random seed.
#' @return A data frame with \code{feature} and \code{importance} (mean AUC
#'   drop), largest first.
#' @examples
#' m <- fit_chargeback_model(merchants_kyb)
#' head(variable_importance(m, merchants_kyb, n_repeats = 2))
#' @export
variable_importance <- function(model, merchants, n_repeats = 5, seed = 1) {
  y <- as.integer(merchants[[model$target]] > model$threshold)
  base <- roc_auc(predict(model, merchants), y)
  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  imp <- vapply(model$features, function(f) {
    mean(vapply(seq_len(n_repeats), function(i) {
      mm <- merchants
      mm[[f]] <- sample(mm[[f]])
      base - roc_auc(predict(model, mm), y)
    }, numeric(1)))
  }, numeric(1))
  out <- data.frame(feature = names(imp), importance = unname(imp),
                    stringsAsFactors = FALSE)
  out <- out[order(-out$importance), ]
  rownames(out) <- NULL
  attr(out, "baseline_auc") <- base
  out
}
