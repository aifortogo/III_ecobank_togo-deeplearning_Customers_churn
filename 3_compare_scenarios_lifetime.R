
# Si l’AUC tombe vers 0,6-0,8, la variable portait la fuite, et il faut la reconstruire avec une date de référence antérieure au churn.
# Si l’AUC reste à 0,97, le churn est simplement bien déterminé par les autres variables du jeu synthétique, et il faudra l’interpréter comme tel.
# 
# Sur la précision : au lieu de 0,5, cherche un seuil qui équilibre rappel et précision selon le coût métier (contacter un client à tort vs en perdre un). Je peux ajouter ce calcul au script si tu veux.


# 
# Le script compare_scenarios_lifetime.R est prêt.
# 
# Contenu
# 
# Un contrôle de lifetime_contract au départ : résumé global et par groupe de churn. Si la durée est très différente entre « Yes » et « No », c’est un indice de fuite.
# 4 scénarios : avec_tout, sans_lifetime, sans_Retention_Camp et sans_les_trois.
# Même architecture et mêmes 3 graines que le script précédent, donc les résultats sont comparables aux tiens.
# 
# Lecture
# 
# Si l’AUC tombe nettement sans lifetime_contract, la fuite vient de là.
# Si elle reste vers 0,97, les autres variables suffisent à prédire le churn, ce qui est fréquent avec des données synthétiques.
# 
# Envoie-moi le tableau de résultats et le contrôle de lifetime_contract, et on décidera de la suite (reconstruction de la variable, seuil de décision).


rm(list = ls())
library(keras3)
library(lime)
library(tidyquant)
library(rsample)
library(recipes)
library(yardstick)
library(corrr)
library(readr)
library(ggplot2)
library(forcats)
library("tidyr")

#churn_data_raw <- read_csv("Data_In/WA_Fn-UseC_-Telco-Customer-Churn.csv")
library(tidyverse)

set.seed(228) # Ensure reproducible randomness

library(readr)
churn_data_raw <- read_csv('E:/data/Projects/AI_4_TOGO/usecase_ecobank_TOGO/1_ecobank_togo_Synthetic_data_generation/computation/R/I_ecobank_togo_Synthetic_data_generation/Data_Out/ecobank_togo_customer_targets.csv')

# diff_dates = difftime(date_2,date_1, units = "days") diff_dates

# churn_modelling$number_months_in_contracts=interval(churn_modelling$Creation_Year,churn_modelling$Last_Active_Date) %/% months(1) 

churn_data_raw <- churn_data_raw %>%
  mutate(lifetime_contract = time_length(interval(Creation_Year, Last_Active_Date), unit = "month") %/% 1)




churn_data_raw <- churn_data_raw %>%
  mutate(Churn = case_when(Target_Churn== 1 ~ 'Yes',
                           Target_Churn== 0 ~ 'No',
                           TRUE ~ 'qc_check'),
         Retention = case_when(Target_Retention== 1 ~ 'Yes',
                               Target_Retention== 0 ~ 'No',
                               TRUE ~ 'qc_check'),
         Campaign = case_when(Target_Campaign== 1 ~ 'Yes',
                              Target_Campaign== 0 ~ 'No',
                              TRUE ~ 'qc_check'),
         Credit_Default = case_when(Has_Credit_Default== 1 ~ 'Yes',
                                    Has_Credit_Default== 0 ~ 'No',
                                    TRUE ~ 'qc_check')
  )%>% select(-Target_Churn, -Target_Retention,
              -Target_Campaign,
              -Has_Credit_Default,
              -Branch_ID,-Ecobank_RIB_Account,
              -Bank_Name,-Last_Active_Date)


#churn_data_raw=na.omit(churn_data_raw)
churn_data_raw <- churn_data_raw |> drop_na()

library(DT)
options(kableExtra.auto_format = FALSE)
library("kableExtra")
kbl(cbind(churn_data_raw[1:100, ], churn_data_raw[1:100, ])) %>%
  kable_paper() %>%
  scroll_box(width = "100%", height = "200px")

# Remove unnecessary data
churn_data_tbl <- churn_data_raw %>%
  drop_na() %>%
  select(Churn, everything())

# Split test/training sets
set.seed(100)
train_test_split <- initial_split(churn_data_tbl, prop = 0.8)
train_test_split

# Retrieve train and test sets
train_tbl_with_ids <- training(train_test_split)
test_tbl_with_ids  <- testing(train_test_split)

train_tbl <- select(train_tbl_with_ids, -Customer_ID)
test_tbl <- select(test_tbl_with_ids, -Customer_ID)

# Determine if log transformation improves correlation 
# between TotalCharges and Churn
train_tbl %>%
  select(Churn, Total_Invested) %>%
  mutate(
    Churn = Churn %>% as.factor() %>% as.numeric(),
    LogTotal_Invested = log(Total_Invested)
  ) %>%
  correlate() %>%
  focus(Churn) %>%
  fashion()



#Option 2 : garder uniquement la discrétisation (tranches)
rec_obj <- recipe(Churn ~ ., data = train_tbl) %>%
  step_discretize(Current_Balance, options = list(cuts = 6)) %>%
  step_dummy(all_nominal(), -all_outcomes()) %>%
  step_center(all_predictors(), -all_outcomes()) %>%
  step_scale(all_predictors(), -all_outcomes()) %>%
  prep(data = train_tbl)




x_train_tbl <- bake(rec_obj, new_data = train_tbl) %>% select(-Churn)
x_test_tbl  <- bake(rec_obj, new_data = test_tbl) %>% select(-Churn)

y_train_vec <- ifelse(pull(train_tbl, Churn) == 'Yes', 1, 0)
y_test_vec  <- ifelse(pull(test_tbl, Churn) == 'Yes', 1, 0)
# Comparaison AUC / matrice de confusion : test de lifetime_contract, Retention et Campaign
# Prérequis : train_tbl et test_tbl existent (sans Customer_ID), colonne Churn = "Yes"/"No"

library(keras3)
library(recipes)
library(yardstick)
library(dplyr)
library(tibble)

# --- Contrôle rapide de lifetime_contract ---
cat("Taux de churn (train) :", round(mean(train_tbl$Churn == "Yes"), 3), "\n\n")
cat("lifetime_contract (résumé global) :\n")
print(summary(train_tbl$lifetime_contract))
cat("\nlifetime_contract par groupe de churn :\n")
print(train_tbl %>%
        group_by(Churn) %>%
        summarise(n = n(),
                  min = min(lifetime_contract),
                  mediane = median(lifetime_contract),
                  moyenne = mean(lifetime_contract),
                  max = max(lifetime_contract)))

# --- Scénarios ---
scenarios <- list(
  avec_tout           = character(0),
  sans_lifetime       = "lifetime_contract",
  sans_Retention_Camp = c("Retention", "Campaign"),
  sans_les_trois      = c("Retention", "Campaign", "lifetime_contract")
)

seeds <- 1:3  # plusieurs graines : un réseau seul est bruité

run_model <- function(drop_cols, seed) {
  tr <- select(train_tbl, -any_of(drop_cols))
  te <- select(test_tbl,  -any_of(drop_cols))

  rec <- recipe(Churn ~ ., data = tr) %>%
    step_discretize(Current_Balance, options = list(cuts = 6)) %>%
    step_dummy(all_nominal(), -all_outcomes()) %>%
    step_center(all_predictors(), -all_outcomes()) %>%
    step_scale(all_predictors(), -all_outcomes()) %>%
    prep(data = tr)

  x_tr <- as.matrix(select(bake(rec, tr), -Churn))
  x_te <- as.matrix(select(bake(rec, te), -Churn))
  y_tr <- as.integer(tr$Churn == "Yes")
  y_te <- as.integer(te$Churn == "Yes")

  set_random_seed(seed)
  model <- keras_model_sequential(input_shape = ncol(x_tr)) %>%
    layer_dense(units = 32, activation = "relu") %>%
    layer_dropout(rate = 0.3) %>%
    layer_dense(units = 16, activation = "relu") %>%
    layer_dropout(rate = 0.3) %>%
    layer_dense(units = 1, activation = "sigmoid") %>%
    compile(
      optimizer = optimizer_adam(learning_rate = 0.001),
      loss      = "binary_crossentropy",
      metrics   = list("accuracy", metric_auc(name = "auc"))
    )

  w <- sum(y_tr == 0) / sum(y_tr == 1)

  fit(
    model, x = x_tr, y = y_tr,
    batch_size = 50, epochs = 100, validation_split = 0.30,
    class_weight = list("0" = 1, "1" = w),
    callbacks = list(callback_early_stopping(
      monitor = "val_auc", mode = "max", patience = 10,
      restore_best_weights = TRUE)),
    verbose = 0
  )

  prob <- predict(model, x_te, verbose = 0)[, 1]

  tibble(
    truth    = factor(y_te,                   levels = c(1, 0), labels = c("Yes", "No")),
    estimate = factor(as.integer(prob > 0.5), levels = c(1, 0), labels = c("Yes", "No")),
    prob     = prob
  )
}

results   <- list()
conf_mats <- list()

for (sc in names(scenarios)) {
  for (s in seeds) {
    cat("Scénario :", sc, "| graine :", s, "\n")
    est <- run_model(scenarios[[sc]], s)

    results[[length(results) + 1]] <- tibble(
      scenario  = sc,
      seed      = s,
      auc       = roc_auc(est, truth, prob)$.estimate,
      accuracy  = accuracy(est, truth, estimate)$.estimate,
      recall    = sens(est, truth, estimate)$.estimate,
      precision = precision(est, truth, estimate)$.estimate
    )

    if (s == seeds[1]) conf_mats[[sc]] <- conf_mat(est, truth, estimate)
  }
}

results_tbl <- bind_rows(results)

summary_tbl <- results_tbl %>%
  group_by(scenario) %>%
  summarise(across(c(auc, accuracy, recall, precision),
                   list(mean = mean, sd = sd), .names = "{.col}_{.fn}"),
            .groups = "drop")

print(summary_tbl, width = Inf)

for (sc in names(conf_mats)) {
  cat("\nMatrice de confusion :", sc, "(graine", seeds[1], ")\n")
  print(conf_mats[[sc]])
}

# Lecture :
# - AUC qui chute sans lifetime_contract (vers 0,6-0,8) : la variable portait la fuite,
#   à reconstruire avec une date de référence antérieure au churn.
# - AUC qui reste ~0,97 : le churn est bien déterminé par les autres variables
#   (typique de données synthétiques générées par des règles).
# - Un écart inférieur à l'écart-type entre graines n'est pas fiable.



library(ggplot2)

ggplot(summary_tbl, aes(x = reorder(scenario, auc_mean), y = auc_mean)) +
  geom_errorbar(aes(ymin = auc_mean - auc_sd, ymax = auc_mean + auc_sd),
                width = 0.15) +
  geom_point(size = 3) +
  geom_point(data = results_tbl, aes(x = scenario, y = auc),
             alpha = 0.4, shape = 1, size = 2) +   # une graine = un cercle
  geom_text(aes(label = sprintf("%.3f", auc_mean)), vjust = -1.2, size = 3.5) +
  coord_flip() +
  labs(title = "AUC moyenne par scénario",
       subtitle = "Point = moyenne, barre = ± 1 écart-type, cercles = graines",
       x = NULL, y = "AUC (jeu de test)") +
  theme_minimal()

ggsave("auc_par_scenario.png", width = 7, height = 4, dpi = 300)






library(ggplot2)
library(tidyr)
library(dplyr)

metrics_long <- results_tbl %>%
  pivot_longer(c(auc, recall, precision),
               names_to = "metrique", values_to = "valeur") %>%
  mutate(metrique = factor(metrique,
                           levels = c("auc", "recall", "precision"),
                           labels = c("AUC", "Rappel", "Précision")))

metrics_sum <- metrics_long %>%
  group_by(scenario, metrique) %>%
  summarise(moy = mean(valeur), sd = sd(valeur), .groups = "drop")

p <- ggplot(metrics_sum, aes(x = scenario, y = moy)) +
  geom_errorbar(aes(ymin = moy - sd, ymax = moy + sd), width = 0.15) +
  geom_point(size = 3) +
  geom_point(data = metrics_long, aes(y = valeur),
             alpha = 0.4, shape = 1, size = 2) +
  geom_text(aes(label = sprintf("%.3f", moy)), vjust = -1.2, size = 3) +
  facet_wrap(~ metrique, scales = "free_y") +
  labs(title = "Performance par scénario",
       subtitle = "Point = moyenne, barre = ± 1 écart-type, cercles = graines",
       x = NULL, y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

p
ggsave("metriques_par_scenario.png", p, width = 11, height = 4.5, dpi = 300)