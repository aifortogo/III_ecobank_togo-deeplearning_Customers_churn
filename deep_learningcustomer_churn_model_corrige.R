rm(list = ls())

library(keras3)
library(lime)
library(tidyquant)   # charge aussi tibble, dplyr, ggplot2, tidyr...
library(rsample)
library(recipes)
library(yardstick)
library(corrr)
library(readr)
library(forcats)

# Retire l'option globale obsolète si elle traîne dans la session
options(yardstick.event_first = NULL)

# --- Données ---
churn_data_raw <- read_csv("Data_In/WA_Fn-UseC_-Telco-Customer-Churn.csv")

churn_data_tbl <- churn_data_raw %>%
  drop_na() %>%
  select(Churn, everything())

# --- Train / test ---
set.seed(100)
train_test_split <- initial_split(churn_data_tbl, prop = 0.8)

train_tbl_with_ids <- training(train_test_split)
test_tbl_with_ids  <- testing(train_test_split)

train_tbl <- select(train_tbl_with_ids, -customerID)
test_tbl  <- select(test_tbl_with_ids, -customerID)

# Le log de TotalCharges améliore-t-il la corrélation avec Churn ?
train_tbl %>%
  select(Churn, TotalCharges) %>%
  mutate(
    Churn           = Churn %>% as.factor() %>% as.numeric(),
    LogTotalCharges = log(TotalCharges)
  ) %>%
  correlate() %>%
  focus(Churn) %>%
  fashion()

# --- Recipe ---
# num_breaks remplace options = list(cuts = 6) dans les versions récentes de recipes
rec_obj <- recipe(Churn ~ ., data = train_tbl) %>%
  step_discretize(tenure, num_breaks = 6) %>%
  step_log(TotalCharges) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_center(all_predictors()) %>%
  step_scale(all_predictors()) %>%
  prep(training = train_tbl)

x_train_tbl <- bake(rec_obj, new_data = train_tbl) %>% select(-Churn)
x_test_tbl  <- bake(rec_obj, new_data = test_tbl)  %>% select(-Churn)

y_train_vec <- ifelse(pull(train_tbl, Churn) == "Yes", 1, 0)
y_test_vec  <- ifelse(pull(test_tbl,  Churn) == "Yes", 1, 0)

# --- Modèle (keras3 : input_shape se donne à keras_model_sequential) ---
model_keras <- keras_model_sequential(input_shape = ncol(x_train_tbl)) %>%
  layer_dense(units = 16, kernel_initializer = "random_uniform", activation = "relu") %>%
  layer_dropout(rate = 0.1) %>%
  layer_dense(units = 16, kernel_initializer = "random_uniform", activation = "relu") %>%
  layer_dropout(rate = 0.1) %>%
  layer_dense(units = 1, kernel_initializer = "random_uniform", activation = "sigmoid") %>%
  compile(
    optimizer = "adam",
    loss      = "binary_crossentropy",
    metrics   = "accuracy"
  )

history <- fit(
  object           = model_keras,
  x                = as.matrix(x_train_tbl),
  y                = y_train_vec,
  batch_size       = 50,
  epochs           = 35,
  validation_split = 0.30,
  verbose          = 0
)

# Sauvegarde du modèle (format .keras ; save_model_hdf5 est obsolète)
dir.create("model", showWarnings = FALSE)
save_model(model_keras, "model/customer_churn.keras", overwrite = TRUE)

plot(history) +
  theme_tq() +
  scale_color_tq() +
  scale_fill_tq() +
  labs(title = "Deep Learning Training Results")

# --- Prédictions (un seul appel à predict) ---
yhat_keras_prob_vec  <- predict(model_keras, as.matrix(x_test_tbl), verbose = 0) %>%
  as.vector()
yhat_keras_class_vec <- as.integer(yhat_keras_prob_vec > 0.5)

# --- Métriques (niveaux : no, yes -> event_level = "second") ---
estimates_keras_tbl <- tibble(
  truth      = as.factor(y_test_vec)          %>% fct_recode(yes = "1", no = "0"),
  estimate   = as.factor(yhat_keras_class_vec) %>% fct_recode(yes = "1", no = "0"),
  class_prob = yhat_keras_prob_vec
)

estimates_keras_tbl

estimates_keras_tbl %>% conf_mat(truth, estimate)
estimates_keras_tbl %>% metrics(truth, estimate)
estimates_keras_tbl %>% roc_auc(truth, class_prob, event_level = "second")

tibble(
  precision = precision_vec(estimates_keras_tbl$truth, estimates_keras_tbl$estimate,
                            event_level = "second"),
  recall    = recall_vec(estimates_keras_tbl$truth, estimates_keras_tbl$estimate,
                         event_level = "second")
)

estimates_keras_tbl %>% f_meas(truth, estimate, beta = 1, event_level = "second")

# --- Méthodes lime pour keras3 (avant lime() et explain()) ---
model_type_keras <- function(x, ...) "classification"

predict_model_keras <- function(x, newdata, type, ...) {
  pred <- as.numeric(predict(x, as.matrix(newdata), verbose = 0))
  data.frame(No = 1 - pred, Yes = pred)
}

# On récupère la classe réelle du modèle plutôt que de la deviner
keras_cls <- class(model_keras)[1]
registerS3method("model_type",    keras_cls, model_type_keras,    envir = asNamespace("lime"))
registerS3method("predict_model", keras_cls, predict_model_keras, envir = asNamespace("lime"))

# Test rapide
predict_model(x = model_keras, newdata = x_test_tbl, type = "raw") %>%
  as_tibble()

# Probabilité de churn pour chaque client du jeu de test
test_tbl_with_ids$churn_prob <- estimates_keras_tbl$class_prob

# --- LIME ---
explainer <- lime::lime(
  x              = x_train_tbl,
  model          = model_keras,
  bin_continuous = FALSE
)

n_cases <- 4

explanation <- lime::explain(
  x            = x_test_tbl[1:n_cases, ],
  explainer    = explainer,
  n_labels     = 1,
  n_features   = 4,
  kernel_width = 0.5
)

plot_features(explanation) +
  labs(title = "LIME Feature Importance Visualization",
       subtitle = paste("Hold Out (Test) Set, First", n_cases, "Cases Shown"))

plot_explanations(explanation) +
  labs(title = "LIME Feature Importance Heatmap",
       subtitle = paste("Hold Out (Test) Set, First", n_cases, "Cases Shown"))

# --- Sauvegarde des objets R (hors modèle et explainer, non sérialisables par save()) ---
save(list = setdiff(ls(), c("model_keras", "explainer")),
     file = "Data_In/customer_churn.RData")
