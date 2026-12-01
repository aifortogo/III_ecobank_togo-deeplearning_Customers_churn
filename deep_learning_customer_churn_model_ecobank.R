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

# Building our Artificial Neural Network
model_keras <- keras_model_sequential()

model_keras <- keras_model_sequential(input_shape = ncol(x_train_tbl)) %>%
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

w <- sum(y_train_vec == 0) / sum(y_train_vec == 1)

history <- fit(
  model_keras,
  x = as.matrix(x_train_tbl), y = y_train_vec,
  batch_size = 50, epochs = 100, validation_split = 0.30,
  class_weight = list("0" = 1, "1" = w),
  callbacks = list(callback_early_stopping(
    monitor = "val_auc", mode = "max", patience = 10,
    restore_best_weights = TRUE)),
  verbose = 0
)

dir.create("model", showWarnings = FALSE)
save_model(model_keras, "model/customer_churn_ecobank.keras")

plot(history)

# Predicted Class
yhat_keras_class_vec <- predict(object = model_keras, x = as.matrix(x_test_tbl)) %>%
  round() %>%
  as.vector()



# Predicted Class Probability
# Utilisez simplement predict() pour obtenir les probabilités
yhat_keras_prob_vec <- predict(object = model_keras, x = as.matrix(x_test_tbl)) %>%
  as.vector()


# Format test data and predictions for yardstick metrics
estimates_keras_tbl <- tibble(
  truth      = as.factor(y_test_vec) %>% fct_recode(yes = "1", no = "0"),
  estimate   = as.factor(yhat_keras_class_vec) %>% fct_recode(yes = "1", no = "0"),
  class_prob = yhat_keras_prob_vec
)

estimates_keras_tbl

estimates_keras_tbl %>% conf_mat(truth, estimate)

estimates_keras_tbl %>% metrics(truth, estimate)

estimates_keras_tbl %>% roc_auc(truth, class_prob)

#options(yardstick.event_first = FALSE)
options(yardstick.event_first = NULL)
# Precision
library(tibble)
library(yardstick)

# Precision et Recall calculés correctement selon la version moderne
tibble(
  precision = estimates_keras_tbl %>% precision(truth, estimate, event_level = "first"),
  recall    = estimates_keras_tbl %>% recall(truth, estimate, event_level = "first")
)

estimates_keras_tbl %>% roc_auc(truth, class_prob, event_level = "second")
estimates_keras_tbl %>% precision(truth, estimate, event_level = "second")
estimates_keras_tbl %>% recall(truth, estimate, event_level = "second")
estimates_keras_tbl %>% f_meas(truth, estimate, beta = 1, event_level = "second")
# F1-Statistic
estimates_keras_tbl %>% f_meas(truth, estimate, beta = 1, event_level = "first")


model_type.keras.src.models.sequential.Sequential <- function(x, ...) "classification"

predict_model.keras.src.models.sequential.Sequential <- function(x, newdata, type, ...) {
  pred <- predict(x, as.matrix(newdata), verbose = 0)[, 1]
  data.frame(Yes = pred, No = 1 - pred)
}

predictions <- predict_model(x = model_keras, newdata = x_test_tbl, type = "raw") %>%
  tibble::as_tibble()

test_tbl_with_ids$churn_prob <- predictions$Yes


# Run lime() on training set
explainer <- lime::lime(
  x              = x_train_tbl, 
  model          = model_keras, 
  bin_continuous = FALSE)

# Run explain() on explainer
library(lime)

# 1. Associer la méthode model_type à la nouvelle classe Keras
model_type.keras.src.models.sequential.Sequential <- function(x, ...) {
  return("classification")
}

# 2. Associer la méthode predict_model à la nouvelle classe Keras
predict_model.keras.src.models.sequential.Sequential <- function(x, newdata, type, ...) {
  # Conversion des données en matrice pour Keras
  pred <- predict(object = x, x = as.matrix(newdata))
  
  # Formatage du résultat sous forme de dataframe (No / Yes)
  return(data.frame(No = 1 - pred, Yes = pred))
}


explanation <- lime::explain(
  x            = x_test_tbl[1, ], 
  explainer    = explainer, 
  n_labels     = 1, 
  n_features   = 4,
  kernel_width = 0.5
)



exists("explanation")
# Tracer le graphique des variables clés



plot_features(explanation) +
  labs(title = "LIME Feature Importance Visualization",
       subtitle = "Hold Out (Test) Set, First 10 Cases Shown")


idx <- order(predictions$Yes, decreasing = TRUE)[1:8]
explanation <- lime::explain(x_test_tbl[idx, ], explainer,
                             n_labels = 1, n_features = 4, kernel_width = 0.5)
plot_features(explanation, ncol = 2)




plot_explanations(explanation) +
  labs(title = "LIME Feature Importance Heatmap",
       subtitle = "Hold Out (Test) Set, First 10 Cases Shown")

save(list = ls(), file = 'Data_In/customer_churn_ecobank.RData')
