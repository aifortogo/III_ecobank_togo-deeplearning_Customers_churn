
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



# 
# 
# Il compare 4 scénarios : avec tout, sans Retention, sans Campaign, sans les deux. Chaque scénario est entraîné sur 3 graines, avec la même architecture que la version corrigée. Il affiche l’AUC, l’accuracy, le rappel et la précision (moyenne et écart-type), puis la matrice de confusion de chaque scénario.
# 
# Utilisation : lance-le après avoir créé train_tbl et test_tbl. Compte quelques minutes d’exécution (12 entraînements).
# 
# Lecture des résultats
# 
# Une forte baisse d’AUC sans ces variables veut dire qu’elles portent le signal. Il faut alors vérifier qu’elles sont connues avant le churn, sinon c’est de la fuite.
# Si l’écart est inférieur à l’écart-type entre graines, la différence n’est pas fiable.
# 
# Le seuil de classification est fixé à 0,5. Si le churn est rare, le rappel sera plus informatif que l’accuracy.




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
# Comparaison AUC / matrice de confusion : avec vs sans Retention et Campaign
# Prérequis : train_tbl et test_tbl existent (sans Customer_ID), colonne Churn = "Yes"/"No"

library(keras3)
library(recipes)
library(yardstick)
library(dplyr)
library(tibble)

cat("Taux de churn (train) :", round(mean(train_tbl$Churn == "Yes"), 3), "\n")

scenarios <- list(
  avec_tout      = character(0),
  sans_Retention = "Retention",
  sans_Campaign  = "Campaign",
  sans_les_deux  = c("Retention", "Campaign")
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
    truth    = factor(y_te,                levels = c(1, 0), labels = c("Yes", "No")),
    estimate = factor(as.integer(prob > 0.5), levels = c(1, 0), labels = c("Yes", "No")),
    prob     = prob
  )
}

results <- list()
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
# - Si l'AUC chute fortement sans Retention/Campaign, ces variables portaient
#   l'essentiel du signal : vérifier qu'elles sont connues AVANT le churn (fuite sinon).
# - Si l'écart est inférieur à l'écart-type entre graines, la différence n'est pas fiable.

# 
# Conclusion : Retention et Campaign ne changent rien. L’AUC est de 0,976 à 0,978 dans les 4 scénarios, avec un écart-type d’environ 0,003, donc les différences sont du bruit. Ces deux variables ne sont pas la source d’une fuite.
# 
# Ce que disent les résultats
# 
# L’AUC de 0,98 est très élevée pour du churn, et elle ne dépend pas de ces deux variables. Le signal vient d’ailleurs : soit les données synthétiques sont générées par des règles simples, soit une autre variable est trop liée au churn.
# L’accuracy est trompeuse. Le test compte 69 churners sur 952 (7 %), donc prédire « No » pour tout le monde donnerait déjà environ 93 %. Le modèle est à 92,5-92,9 %, soit pas mieux sur ce critère.
#                                                               Le rappel est bon (91 %, 63 churners trouvés sur 69), mais la précision est d’environ 50 % : pour 63 vrais churners, il y a 66 à 71 faux positifs. Les poids de classe et le seuil de 0,5 poussent le modèle à trop alerter.
#                                                                                  
#                                                                                  Le suspect suivant : lifetime_contract
#                                                                                  C’était la variable n°1 dans ton explication lime. Elle est calculée à partir de Last_Active_Date, qui est très probablement liée au churn (un client parti n’est plus actif). Autre point à vérifier : Creation_Year est numérique (une année), donc interval(Creation_Year, Last_Active_Date) ne calcule pas une vraie durée en mois. Contrôle les valeurs avec summary(churn_data_raw$lifetime_contract).