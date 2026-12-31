# fraudora

Merchant onboarding risk, behavioural deviation scoring and merchant lifecycle decisions for payment fraud work. Built on synthetic data.

## Install

```r
# from GitHub
remotes::install_github("Olawaleawe/fraudora")

# or from the source tarball
install.packages("fraudora_0.1.0.tar.gz", repos = NULL, type = "source")
```

## Quick start

```r
library(fraudora)
d  <- as_fraudora_data(fraud_transactions, merchants_kyb)   # 60,000 transactions, 1,725 merchants
lc <- merchant_lifecycle(d)                                  # about one second
lc
plot(lc)
lifecycle_report(lc, "report.html")

sim <- simulate_fraudora(n_merchants = 300, n_cards = 300, seed = 1)
score_deviation(sim$transactions)
```

## Main functions

| Area | Functions |
|---|---|
| Data | `as_fraudora_data`, `read_fraudora_csv`, `simulate_fraudora`, `fraudora_example` |
| Onboarding | `onboarding_policy`, `score_onboarding`, `explain_onboarding`, `tier_fraud_table` |
| Deviation | `score_deviation`, `deviation_features`, `explain_deviation`, `score_transaction`, `component_auc` |
| Drift | `merchant_profile`, `merchant_drift`, `drift_validity` |
| Chargeback | `fit_chargeback_model`, `cv_chargeback_model`, `variable_importance` |
| Lifecycle | `composite_risk`, `merchant_lifecycle`, `action_playbook`, `lifecycle_report` |
| Evaluation | `roc_auc`, `average_precision`, `threshold_table`, `score_bands`, `lift_table`, `cost_threshold`, `integration_test` |
| Plots | `plot_roc`, `plot_deviation_bands`, `plot_component_auc`, `plot_actions`, `plot_drift`, `plot_integration` |

## Honest limits

The data is simulated. In it, onboarding facts do not predict card fraud (AUC about 0.5) but do predict chargebacks (AUC about 0.8). Real portfolios may differ, so validate on your own labelled data before relying on any score.

Authors: Olushina Olawale Awe and Victor Ikumawoyi. https://orcid.org/0000-0002-0442-4519
