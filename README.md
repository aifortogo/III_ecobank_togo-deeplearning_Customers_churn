# Deep learning for customer churn (Ecobank Togo) 🇹🇬

**Step 3 of the [AI for Togo](https://github.com/aifortogo) use case "Customer churn in retail banking".**

This project builds a **neural network in R (keras)** to predict which bank customers are likely to leave, evaluates it, explains individual predictions with LIME, and tests how robust the results are. It follows [step 1](https://github.com/aifortogo/I_ecobank_togo_Synthetic_data_generation) (synthetic data) and [step 2](https://github.com/aifortogo/II_ecobank_togo_customers_churn) (classical models).

> **Disclaimer.** All data is **fictional and randomly generated**. It contains no real customer information. Ecobank Togo is used as a study case only; this project is **not affiliated with, endorsed by or based on data from Ecobank**.

> **Language.** The full report (`.html`) is written in French. This README is in English.

## Business question

Can a neural network identify the customers most at risk of leaving, so that the bank can act before they go? And how far can we trust the result?

## Workflow

| Part | Content |
|---|---|
| 0 | Packages (`keras3`, `recipes`, `rsample`, `yardstick`, `lime`, `tidyverse`, ...) |
| 1 | Read and clean the data, build a customer lifetime variable, recode binary variables |
| 2 | Train / test split (80 % / 20 %) |
| 3 | Feature preparation with a `recipe`: balance in 6 bands, dummy variables, centring and scaling. The recipe is learned on the training set only, to avoid leakage |
| 4 | Neural network: 2 hidden layers (32 and 16 neurons, ReLU), 30 % dropout, sigmoid output, Adam optimiser, class weights for the rare churn class, early stopping on validation AUC |
| 5 | Learning curves, confusion matrix, accuracy, kappa, AUC, precision, recall, F1 |
| 6 | Explaining individual predictions with LIME |
| 7 | Robustness test: remove suspicious variables and repeat with 3 random seeds |
| 8 | Summary charts |

## Main results

Test set of 952 customers, churn rate of about 9 % in the training set.

| Metric | Value |
|---|---|
| Accuracy | 93.2 % |
| ROC AUC | 0.977 |
| Recall (churners found) | 91.3 % |
| Precision | 51.6 % |
| F1 | 0.66 |

The model finds 63 of the 69 real churners, but also flags 59 customers who stay. With rare churn, accuracy alone is misleading; precision and recall tell the real story.

## Robustness test: an important lesson

The same network was retrained without suspicious variables, with 3 seeds each:

| Scenario | AUC (mean) | Accuracy (mean) | Precision (mean) |
|---|---|---|---|
| All variables | 0.978 | 92.4 % | 0.49 |
| Without retention / campaign targets | 0.977 | 92.2 % | 0.49 |
| Without the customer lifetime variable | 0.882 | 77.3 % | 0.22 |
| Without all three | 0.872 | 76.5 % | 0.21 |

The customer lifetime variable carries a large part of the signal. In this project the churn target was **built from business rules** that include recent activity and balance, so a model can partly "rediscover" the rule. A very high AUC should therefore be read with caution: always check that every variable is known **before** the event you want to predict.

## Known limitations (work in progress)

- The lifetime variable is computed from a creation **year**, so it is only an approximation of a duration in months.
- The validation split takes the last 30 % of the rows without shuffling.
- A 0.5 threshold with class weights produces many false positives; other thresholds should be explored.
- Some written conclusions are still being reworded.

These points are kept visible on purpose: they make good discussion material for students.

## Repository content

- `III_ecobank_togo_deeplearning_Customers_churn.html`: the full report with code and results (French)
- R code and source files of the report
- Data: read from step 1 (`Data_Out/ecobank_togo_customer_targets.csv`)

## How to run

```r
install.packages(c("tidyverse", "rsample", "recipes", "yardstick", "lime",
                   "tidyquant", "corrr", "keras3"))
keras3::install_keras()   # one-time setup of the deep learning backend
# Update the path of the input CSV at the top of the script, then knit the report.
```

## Next steps

- [ ] Fix the lifetime variable and the validation split
- [ ] Tune the decision threshold and compare with gradient boosting
- [ ] Survival analysis (time to churn)
- [ ] Interactive dashboard (flexdashboard / Shiny)
- [ ] From model to business case: costs, benefits and retention actions

## Contribute

Ideas, improvements, corrections and translations are welcome.
Open an **Issue**, or fork the repository and send a **Pull Request**. Please use synthetic or public data only.

## License

MIT, see `LICENSE`. You are free to use, adapt and share, with attribution.

## Author

Maurice Teko, [AI for Togo](https://github.com/aifortogo)
