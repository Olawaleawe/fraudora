#' fraudora: Transaction Risk Intelligence for Payments and Merchant Onboarding
#'
#' Fraudora follows a merchant from the first onboarding check to the last
#' settled transaction. Five engines work together:
#'
#' \describe{
#'   \item{Onboarding}{\code{\link{onboarding_policy}} and
#'     \code{\link{score_onboarding}} apply a transparent, weighted rule set
#'     (sanctions, politically exposed persons, adverse media, beneficial owner
#'     and director verification, registry status, website evidence) with a
#'     sanctions hard stop.}
#'   \item{Chargeback risk}{\code{\link{fit_chargeback_model}} and
#'     \code{\link{cv_chargeback_model}} learn which onboarding facts predict a
#'     high chargeback ratio, with out-of-fold scores.}
#'   \item{Deviation}{\code{\link{score_deviation}} compares every transaction
#'     with the past behaviour of the same card. Baselines use earlier
#'     transactions only, so there is no look-ahead.}
#'   \item{Drift}{\code{\link{merchant_drift}} watches merchants after
#'     approval for changes in flagged share, e-commerce share, cross-border
#'     share and ticket size.}
#'   \item{Decisions}{\code{\link{merchant_lifecycle}} combines all signals into
#'     a composite score and a graded action (standard, enhanced, reserve,
#'     hold or block). \code{\link{score_transaction}} scores one live
#'     transaction against its card history.}
#' }
#'
#' Everything can be tried without real payment data through
#' \code{\link{simulate_fraudora}} and the bundled datasets
#' \code{\link{fraud_transactions}} and \code{\link{merchants_kyb}}.
#'
#' Results on simulated data show how the tools behave. They are not evidence
#' of performance on any real portfolio, and the scores support, but do not
#' replace, decisions by a trained analyst.
#'
#' @keywords internal
#' @importFrom graphics abline axis barplot boxplot hist legend lines mtext
#'   par plot points text title
#' @importFrom grDevices adjustcolor
#' @importFrom stats aggregate approx complete.cases cor median plogis predict
#'   quantile rbeta rbinom rexp rgamma rlnorm rnorm rpois runif sd setNames
#' @importFrom utils head read.csv tail write.csv
"_PACKAGE"
