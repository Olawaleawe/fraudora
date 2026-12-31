#' Merchant onboarding policy
#'
#' A transparent, additive rule set for screening merchants at onboarding. Each
#' rule that fires adds its weight to a score that is capped at 100. A
#' sanctions match is a hard stop whatever the score.
#'
#' The rules fall into two groups. \emph{Compliance} rules cover sanctions,
#' politically exposed persons, adverse media, verification of owners,
#' directors, address, bank account and legal name, website evidence,
#' ownership change and registry status. \emph{Financial} rules add points for
#' very young companies, very new websites, and observed chargeback and refund
#' ratios. The composite engine uses the compliance score alone, because the
#' financial rules overlap with the chargeback model.
#'
#' @param preset \code{"default"}, \code{"strict"} (weights multiplied by 1.25)
#'   or \code{"lenient"} (weights multiplied by 0.75).
#' @param weights Optional named numeric vector that overrides single rule
#'   weights, for example \code{c(pep = 20)}. Use \code{names(onboarding_policy()$weights)}
#'   to list rule names.
#' @param review Score at which a merchant goes to manual review.
#' @param reject Score at which a merchant is rejected.
#' @param young_days Two company-age cut-offs in days. Younger than the first
#'   adds the \code{young_company_180} weight, younger than the second adds
#'   \code{young_company_365}.
#' @param new_website_days A website younger than this adds the
#'   \code{new_website} weight.
#' @param chargeback_limit,refund_limit Ratios above which the chargeback and
#'   refund rules fire.
#' @return An object of class \code{fraudora_policy}.
#' @seealso \code{\link{score_onboarding}}
#' @examples
#' p <- onboarding_policy()
#' p
#' onboarding_policy("strict", weights = c(pep = 25))
#' @export
onboarding_policy <- function(preset = c("default", "strict", "lenient"),
                              weights = NULL, review = 25, reject = 50,
                              young_days = c(180, 365), new_website_days = 90,
                              chargeback_limit = 0.02, refund_limit = 0.03) {
  preset <- match.arg(preset)
  base <- c(
    sanctions = 40, pep = 15, adverse_media = 15, ubo_unverified = 15,
    director_unverified = 10, address_unverified = 8, bank_mismatch = 12,
    legal_unverified = 8, no_website = 5, domain_mismatch = 4,
    no_domain_email = 3, ownership_change = 6,
    young_company_180 = 10, young_company_365 = 5, new_website = 5,
    high_chargeback = 10, high_refunds = 5
  )
  mult <- switch(preset, default = 1, strict = 1.25, lenient = 0.75)
  w <- base * mult
  if (!is.null(weights)) {
    if (is.null(names(weights)) || !all(names(weights) %in% names(base))) {
      stop("`weights` must be a named vector using rule names: ",
           paste(names(base), collapse = ", "), call. = FALSE)
    }
    w[names(weights)] <- weights
  }
  status_points <- c(verified_active = 0, pending_verification = 8,
                     could_not_verify = 15, inactive_or_dissolved = 25) * mult
  groups <- c(rep("compliance", 12), rep("financial", 5))
  names(groups) <- names(base)
  if (length(young_days) != 2 || young_days[1] > young_days[2]) {
    stop("`young_days` must be two increasing day counts.", call. = FALSE)
  }
  if (review >= reject) stop("`review` must be below `reject`.", call. = FALSE)
  structure(list(weights = w, groups = groups, status_points = status_points,
                 review = review, reject = reject, young_days = young_days,
                 new_website_days = new_website_days,
                 chargeback_limit = chargeback_limit,
                 refund_limit = refund_limit, preset = preset),
            class = "fraudora_policy")
}

#' @export
print.fraudora_policy <- function(x, ...) {
  cat("<fraudora_policy> preset:", x$preset, "\n")
  cat("  review at", x$review, "| reject at", x$reject,
      "| sanctions match = hard stop\n")
  tab <- data.frame(rule = names(x$weights), weight = unname(x$weights),
                    group = unname(x$groups[names(x$weights)]))
  print(tab, row.names = FALSE)
  cat("  registry status points:",
      paste(names(x$status_points), x$status_points, sep = "=", collapse = ", "),
      "\n")
  invisible(x)
}

# Fired fraction (0 or 1) for every rule. NA verification fields count as not
# verified; NA risk flags count as clear.
rule_matrix <- function(m, policy) {
  n <- nrow(m)
  get <- function(col, na) {
    if (col %in% names(m)) flag01(m[[col]], na) else rep(na, n)
  }
  st <- if ("status" %in% names(m)) as.character(m$status) else
    rep("verified_active", n)
  inc <- if ("inc_days" %in% names(m)) m$inc_days else rep(Inf, n)
  inc[is.na(inc)] <- Inf
  wage <- if ("website_age_days" %in% names(m)) m$website_age_days else
    rep(Inf, n)
  wage[is.na(wage)] <- Inf
  has_web <- get("website", 0) == 1
  R <- cbind(
    sanctions = get("sanctions", 0),
    pep = get("pep", 0),
    adverse_media = get("adverse_media", 0),
    ubo_unverified = 1 - get("ubo_verified", 0),
    director_unverified = 1 - get("dir_verified", 0),
    address_unverified = 1 - get("address_verified", 0),
    bank_mismatch = 1 - get("bank_match", 0),
    legal_unverified = 1 - get("legal_verified", 0),
    no_website = 1 - get("website", 0),
    domain_mismatch = 1 - get("domain_match", 0),
    no_domain_email = 1 - get("domain_email", 0),
    ownership_change = get("ownership_change", 0),
    young_company_180 = as.numeric(inc < policy$young_days[1]),
    young_company_365 = as.numeric(inc >= policy$young_days[1] &
                                     inc < policy$young_days[2]),
    new_website = as.numeric(has_web & wage < policy$new_website_days),
    high_chargeback = as.numeric(get("chargeback_ratio", 0) >
                                   policy$chargeback_limit),
    high_refunds = as.numeric(get("refund_ratio", 0) > policy$refund_limit)
  )
  unknown <- setdiff(unique(st), names(policy$status_points))
  if (length(unknown)) {
    warning("Unknown registry status treated as could_not_verify: ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }
  sp <- policy$status_points[st]
  sp[is.na(sp)] <- policy$status_points[["could_not_verify"]]
  list(R = R, status_points = unname(sp))
}

#' Score merchants against the onboarding policy
#'
#' @param merchants A data frame of merchant facts. See
#'   \code{\link{merchants_kyb}} for the columns. Missing columns are treated as
#'   not verified (verification fields) or clear (risk flags).
#' @param policy A \code{\link{onboarding_policy}}.
#' @return A data frame of class \code{fraudora_onboarding} with
#'   \code{merchant_id}, \code{score} (0 to 100), \code{compliance_score},
#'   \code{financial_score}, \code{hard_stop}, \code{tier}
#'   (\code{"approve"}, \code{"review"} or \code{"reject"}) and
#'   \code{n_rules} (rules that fired). The per-rule points are stored in the
#'   \code{"contributions"} attribute and used by \code{\link{explain_onboarding}}.
#' @examples
#' ob <- score_onboarding(merchants_kyb)
#' table(ob$tier)
#' head(ob)
#' @export
score_onboarding <- function(merchants, policy = onboarding_policy()) {
  m <- check_merchants(merchants)
  rm <- rule_matrix(m, policy)
  pts <- sweep(rm$R, 2, policy$weights[colnames(rm$R)], `*`)
  comp_cols <- names(policy$groups)[policy$groups == "compliance"]
  fin_cols <- names(policy$groups)[policy$groups == "financial"]
  comp <- rowSums(pts[, comp_cols, drop = FALSE]) + rm$status_points
  fin <- rowSums(pts[, fin_cols, drop = FALSE])
  score <- pmin(100, comp + fin)
  hard <- rm$R[, "sanctions"] == 1
  tier <- ifelse(hard | score >= policy$reject, "reject",
                 ifelse(score >= policy$review, "review", "approve"))
  out <- data.frame(
    merchant_id = m$merchant_id, score = score,
    compliance_score = pmin(100, comp), financial_score = fin,
    hard_stop = hard, tier = factor(tier, c("approve", "review", "reject")),
    n_rules = rowSums(rm$R > 0) + (rm$status_points > 0),
    stringsAsFactors = FALSE
  )
  contrib <- cbind(pts, registry_status = rm$status_points)
  rownames(contrib) <- m$merchant_id
  attr(out, "contributions") <- contrib
  attr(out, "policy") <- policy
  class(out) <- c("fraudora_onboarding", "data.frame")
  out
}

#' @export
print.fraudora_onboarding <- function(x, ...) {
  cat("<fraudora_onboarding>", nrow(x), "merchants\n")
  tb <- table(x$tier)
  cat("  approve:", tb[["approve"]], "| review:", tb[["review"]],
      "| reject:", tb[["reject"]], "| sanctions hard stops:",
      sum(x$hard_stop), "\n")
  y <- as.data.frame(x)
  attr(y, "contributions") <- NULL
  attr(y, "policy") <- NULL
  print(utils::head(y, 6), row.names = FALSE)
  if (nrow(x) > 6) cat("  ...\n")
  invisible(x)
}

#' Explain one merchant's onboarding score
#'
#' @param x Result of \code{\link{score_onboarding}}.
#' @param merchant_id The merchant to explain.
#' @return A data frame of the rules that added points, largest first.
#' @examples
#' ob <- score_onboarding(merchants_kyb)
#' worst <- ob$merchant_id[which.max(ob$score)]
#' explain_onboarding(ob, worst)
#' @export
explain_onboarding <- function(x, merchant_id) {
  contrib <- attr(x, "contributions")
  if (is.null(contrib)) stop("`x` must come from score_onboarding().", call. = FALSE)
  if (!merchant_id %in% rownames(contrib)) {
    stop("Unknown merchant_id: ", merchant_id, call. = FALSE)
  }
  v <- contrib[merchant_id, ]
  v <- v[v > 0]
  out <- data.frame(rule = names(v), points = unname(v), stringsAsFactors = FALSE)
  out <- out[order(-out$points), ]
  rownames(out) <- NULL
  total <- x$score[x$merchant_id == merchant_id]
  attr(out, "score") <- total
  out
}

#' Share of merchants and fraud by onboarding tier
#'
#' Checks whether an onboarding tier is related to later card fraud. In the
#' bundled simulated data it is not: the three tiers show almost the same fraud
#' rate. That is the reason the package keeps watching merchants after they go
#' live.
#'
#' @param transactions Transactions with \code{merchant_id} and \code{is_fraud}.
#' @param onboarding Result of \code{\link{score_onboarding}} (or any data frame
#'   with \code{merchant_id} and a \code{tier} column).
#' @return A data frame with one row per tier: merchants, transactions, frauds
#'   and fraud rate.
#' @examples
#' d <- fraudora_example(n_cards = 60)
#' ob <- score_onboarding(d$merchants)
#' tier_fraud_table(d$transactions, ob)
#' @export
tier_fraud_table <- function(transactions, onboarding) {
  require_cols(transactions, c("merchant_id", "is_fraud"), "transactions")
  idx <- match(transactions$merchant_id, onboarding$merchant_id)
  tier <- onboarding$tier[idx]
  ok <- !is.na(tier)
  tier <- droplevels(factor(tier[ok]))
  y <- transactions$is_fraud[ok]
  data.frame(
    tier = levels(tier),
    merchants = as.vector(table(
      factor(onboarding$tier, levels(tier))[
        onboarding$merchant_id %in% transactions$merchant_id])),
    transactions = as.vector(table(tier)),
    fraud = as.vector(tapply(y, tier, sum)),
    fraud_rate = as.vector(tapply(y, tier, mean))
  )
}
