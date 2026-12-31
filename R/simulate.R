#' Simulate payment transactions and merchant onboarding profiles
#'
#' Generates a self-consistent synthetic portfolio that mirrors the structure
#' of the bundled data. The data-generating process was chosen to reproduce
#' the main patterns found in payment data:
#' \itemize{
#'   \item Fraud comes in bursts on compromised cards: larger amounts than the
#'     card's history, new devices, CVV failures, fast repeats and foreign
#'     merchants.
#'   \item Some merchants attract more fraud than others, but this propensity is
#'     \emph{independent} of the onboarding facts, so onboarding rules alone do
#'     not forecast card fraud.
#'   \item The chargeback ratio depends on onboarding facts (young companies,
#'     unverified owners, adverse media, mismatching bank accounts), so a model
#'     built on onboarding data can forecast chargebacks.
#' }
#'
#' @param n_merchants Number of merchants.
#' @param n_cards Number of cards.
#' @param n_days Length of the observation window in days.
#' @param fraud_rate Target share of fraudulent transactions.
#' @param start First day of the window.
#' @param seed Random seed. The global random number state is restored on exit.
#' @return An object of class \code{fraudora_data} with elements
#'   \code{transactions}, \code{merchants} and \code{truth} (the latent merchant
#'   fraud propensity used to generate the data).
#' @examples
#' sim <- simulate_fraudora(n_merchants = 60, n_cards = 40, n_days = 30, seed = 7)
#' sim
#' head(sim$merchants[, c("merchant_id", "status", "inc_days", "chargeback_ratio")])
#' @export
simulate_fraudora <- function(n_merchants = 300, n_cards = 300, n_days = 60,
                              fraud_rate = 0.045, start = "2024-01-01",
                              seed = 1) {
  stopifnot(n_merchants >= 10, n_cards >= 5, n_days >= 7,
            fraud_rate > 0, fraud_rate < 0.5)
  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  }, add = TRUE)
  set.seed(seed)

  t0 <- as.POSIXct(start, tz = "UTC")
  countries <- c("US", "GB", "DE", "FR", "IN", "NG", "BR")
  cty_p <- c(.30, .15, .12, .10, .12, .08, .13)
  mcc_levels <- c("5411", "5732", "5812", "5999", "6211", "7995", "4814", "7311")
  mcc_p <- c(.28, .12, .18, .14, .05, .04, .10, .09)

  # ---- merchants -----------------------------------------------------------
  M <- n_merchants
  q <- rnorm(M)
  fp <- rnorm(M)
  inc_days <- clip(round(rlnorm(M, log(1100), 1.0)) + 30, 30, 9000)
  mcc <- sample(mcc_levels, M, TRUE, mcc_p)
  status <- sample(c("verified_active", "pending_verification",
                     "could_not_verify", "inactive_or_dissolved"), M, TRUE,
                   c(.82, .09, .06, .03))
  bern <- function(eta) rbinom(M, 1, plogis(eta))
  ubo <- bern(2.2 + .6 * q)
  bank <- bern(2.2 + .5 * q)
  adv <- bern(-3.2 - .4 * q)
  addr <- bern(1.8 + .5 * q)
  web <- bern(1.7 + .4 * q)
  eta_cb <- -4.2 - 0.32 * log(inc_days / 365) + 0.7 * (1 - ubo) +
    0.45 * (1 - bank) + 0.55 * adv + 0.35 * (1 - addr) +
    0.3 * (mcc %in% c("7995", "5999", "4814")) +
    0.2 * (status != "verified_active") + rnorm(M, 0, 0.45)
  merchants <- data.frame(
    merchant_id = sprintf("MER%06d", seq_len(M)),
    country = sample(countries, M, TRUE, cty_p),
    mcc = mcc, status = status, inc_days = inc_days,
    directors = 1L + rpois(M, 1.1),
    dir_verified = bern(2.2 + .5 * q), ubo_verified = ubo,
    pep = rbinom(M, 1, .03), sanctions = rbinom(M, 1, .008),
    adverse_media = adv, ownership_change = rbinom(M, 1, .07),
    address_verified = addr, bank_match = bank, website = web,
    website_age_days = web * round(inc_days * runif(M, .1, 1)),
    domain_email = bern(.4 + .5 * q), domain_match = bern(1.4 + .4 * q),
    legal_verified = bern(2.2 + .4 * q),
    chargeback_ratio = round(plogis(eta_cb), 5),
    refund_ratio = round(plogis(-4 + .4 * (mcc == "5732") + rnorm(M, 0, .5)), 5),
    monthly_volume = round(rlnorm(M, 8.5, 1)),
    stringsAsFactors = FALSE
  )
  m_country <- merchants$country
  size_w <- sqrt(merchants$monthly_volume)
  size_w <- size_w / sum(size_w)
  risky_mcc <- ifelse(mcc %in% c("7995", "5999"), 1.5, 1)
  fraud_w <- exp(0.9 * fp) * risky_mcc
  fraud_w <- fraud_w / sum(fraud_w)

  # ---- cards ----------------------------------------------------------------
  C <- n_cards
  home <- sample(countries, C, TRUE, cty_p)
  mu_c <- rlnorm(C, 3.6, .55)
  rate <- rgamma(C, shape = 4, rate = 4 / 0.85)
  pref_hour <- runif(C, 9, 20)
  ecom_pref <- rbeta(C, 3, 5)
  card_age <- round(runif(C, 120, 2500))
  acct_age <- card_age + round(runif(C, 0, 1500))
  account_id <- 100000L + sample.int(ceiling(C * 0.85), C, replace = TRUE)

  entry_for <- function(ch) {
    vapply(ch, function(z) {
      switch(z,
             POS = sample(c("chip", "contactless", "swipe", "manual"), 1,
                          prob = c(.55, .35, .07, .03)),
             ECOM = "manual",
             ATM = sample(c("chip", "swipe"), 1, prob = c(.7, .3)))
    }, character(1), USE.NAMES = FALSE)
  }

  one_card <- function(i) {
    fav <- sample.int(M, 6, prob = size_w)
    n_l <- 1L + rpois(1, rate[i] * n_days)
    day <- sample.int(n_days, n_l, TRUE) - 1
    hour <- (pref_hour[i] + rnorm(n_l, 0, 2.5)) %% 24
    secs <- round(day * 86400 + hour * 3600 + runif(n_l, 0, 3599))
    # occasional quick legitimate repeat at the same merchant
    rep_i <- which(runif(n_l) < 0.06)
    secs <- c(secs, secs[rep_i] + round(runif(length(rep_i), 20, 150)))
    n_l <- length(secs)
    mer <- ifelse(runif(n_l - length(rep_i)) < 0.7,
                  sample(fav, n_l - length(rep_i), TRUE),
                  sample.int(M, n_l - length(rep_i), TRUE, prob = size_w))
    mer <- c(mer, mer[rep_i])
    pe <- min(ecom_pref[i], 0.8)
    ch <- sample(c("POS", "ECOM", "ATM"), n_l, TRUE,
                 prob = c(0.9 - pe, pe, 0.1))
    amt <- mu_c[i] * exp(rnorm(n_l, 0, .45)) * ifelse(ch == "ATM", 2, 1)
    leg <- data.frame(
      secs = secs, merchant = mer, channel = ch, amount = amt,
      new_device = rbinom(n_l, 1, .03), dev_mismatch = rbinom(n_l, 1, .03),
      cvv_bad = rbinom(n_l, 1, .015), distance = rexp(n_l, 1 / 25),
      is_fraud = 0L, stringsAsFactors = FALSE
    )
    n_ep <- rpois(1, fraud_rate * n_l / 3.5)
    fr <- NULL
    if (n_ep > 0) {
      fr <- do.call(rbind, lapply(seq_len(n_ep), function(e) {
        stealth <- runif(1) < 0.35
        b <- if (stealth) 1L + rpois(1, 0.5) else 1L + rpois(1, 2.5)
        s0 <- runif(1, 5 * 86400, n_days * 86400 - 3600)
        ch_f <- sample(c("ECOM", "POS"), b, TRUE,
                       if (stealth) c(.5, .5) else c(.8, .2))
        nd <- rbinom(1, 1, if (stealth) .15 else .6)
        data.frame(
          secs = round(s0 + cumsum(c(0, rexp(b - 1, 1 / 40)))),
          merchant = sample.int(M, b, TRUE, prob = fraud_w),
          channel = ch_f,
          amount = mu_c[i] * (if (stealth) runif(b, .8, 1.6) else
            runif(b, 1.5, 5)) * exp(rnorm(b, 0, .3)),
          new_device = rep(nd, b) * rbinom(b, 1, .95),
          dev_mismatch = rbinom(b, 1, if (stealth) .1 else .35),
          cvv_bad = rbinom(b, 1, if (stealth) .03 else .2),
          distance = rexp(b, 1 / (if (stealth) 80 else 500)), is_fraud = 1L,
          stringsAsFactors = FALSE
        )
      }))
    }
    d <- rbind(leg, fr)
    d <- d[order(d$secs), ]
    n <- nrow(d)
    ts <- as.numeric(t0) + d$secs
    amt <- round(clip(d$amount, 1, 5000), 2)
    # rolling card features, past only
    cs0 <- c(0, cumsum(amt))
    idx <- seq_len(n)
    lo30 <- findInterval(ts - 30 * 86400, ts, left.open = TRUE)
    cnt30 <- idx - 1 - lo30
    sum30 <- cs0[idx] - cs0[lo30 + 1]
    avg30 <- ifelse(cnt30 > 0, sum30 / pmax(cnt30, 1), mu_c[i])
    max90 <- c(mu_c[i] * 2, utils::head(cummax(amt), -1))
    lo1 <- findInterval(ts - 60, ts, left.open = TRUE)
    lo5 <- findInterval(ts - 300, ts, left.open = TRUE)
    lo24 <- findInterval(ts - 86400, ts, left.open = TRUE)
    cvv0 <- c(0, cumsum(d$cvv_bad))
    gap <- c(86400 * 3, diff(ts))
    mer_id <- merchants$merchant_id[d$merchant]
    data.frame(
      account_id = account_id[i], card_id = sprintf("CARD%06d", i),
      merchant_id = mer_id, ts = ts, transaction_amount = amt,
      channel = d$channel, entry_mode = entry_for(d$channel),
      txn_count_1min = idx - 1 - lo1, txn_count_5min = idx - 1 - lo5,
      avg_txn_amount_30d = round(avg30, 2), max_txn_amount_90d = round(max90, 2),
      merchant_category_code = mcc[d$merchant],
      merchant_country = m_country[d$merchant],
      cardholder_country = home[i],
      is_new_merchant = as.integer(!duplicated(d$merchant)),
      is_new_device = d$new_device,
      device_country_mismatch = d$dev_mismatch,
      distance_from_last_txn_km = round(d$distance, 2),
      time_since_last_txn_sec = round(gap),
      cvv_result = ifelse(d$cvv_bad == 1, "mismatch", "match"),
      cvv_fail_count_24h = cvv0[idx + 1] - cvv0[lo24 + 1],
      card_age_days = card_age[i], account_age_days = acct_age[i],
      historical_fraud_flag = c(0L, utils::head(cummax(d$is_fraud), -1)),
      is_fraud = d$is_fraud, fp = fp[d$merchant],
      stringsAsFactors = FALSE
    )
  }

  tx <- do.call(rbind, lapply(seq_len(C), one_card))
  tx <- tx[order(tx$ts, tx$card_id), ]
  tx$transaction_id <- seq_len(nrow(tx))
  tx$transaction_timestamp <- as.POSIXct(tx$ts, origin = "1970-01-01", tz = "UTC")
  tx$cross_border_flag <- as.integer(tx$merchant_country != tx$cardholder_country)
  tx$merchant_fraud_rate_30d <- round(
    clip(rbeta(nrow(tx), 1, 40) * exp(.6 * tx$fp), 0, 1), 4)
  tx$fp <- NULL
  tx$ts <- NULL
  first <- c("transaction_id", "account_id", "card_id", "merchant_id",
             "transaction_timestamp")
  tx <- tx[, c(first, setdiff(names(tx), first))]
  rownames(tx) <- NULL

  n_tx <- table(tx$merchant_id)
  n_fr <- tapply(tx$is_fraud, tx$merchant_id, sum)
  merchants$txn_count <- as.integer(n_tx[merchants$merchant_id])
  merchants$fraud_count <- as.integer(n_fr[merchants$merchant_id])
  merchants$txn_count[is.na(merchants$txn_count)] <- 0L
  merchants$fraud_count[is.na(merchants$fraud_count)] <- 0L

  out <- as_fraudora_data(tx, merchants)
  out$truth <- data.frame(merchant_id = merchants$merchant_id,
                          fraud_propensity = fp, stringsAsFactors = FALSE)
  out$params <- list(n_merchants = M, n_cards = C, n_days = n_days,
                     fraud_rate = fraud_rate, seed = seed)
  out
}
