
churn_data_raw <- read_csv('E:/data/Projects/AI_4_TOGO/usecase_ecobank_TOGO/1_ecobank_togo_Synthetic_data_generation/computation/R/I_ecobank_togo_Synthetic_data_generation/Data_Out/ecobank_togo_customer_targets.csv')
churn_data_raw <- churn_data_raw %>%
  mutate(lifetime_contract = time_length(
    interval(Creation_Year, Last_Active_Date), unit = "month") %/% 1)

churn_data_raw_num <-churn_data_raw %>%select(where(is.numeric))
churn_data_raw_num %>% head()

churn_data_raw_not_num <-churn_data_raw %>%select(!where(is.numeric))
churn_data_raw_not_num %>% head()

churn_data_discretized <- discretizeDF(churn_data_raw_num,
  # Configuration spécifique colonne par colonne
  methods = list(
    Age = list(
      method = "frequency", 
      breaks = 4, 
      labels = c("Jeune", "Adulte", "Senior", "Âgé")),
    Creation_Year  = list(
      method = "interval", 
      breaks = 3, 
      labels = c("Nouveau", "Intermédiaire", "Fidèle"))),
  
  # Comportement par défaut si une colonne n'est pas listée ci-dessus
  default = list(method = "frequency", breaks = 5) 
)



churn_data_raw <- churn_data_raw %>%
  mutate(
    Churn          = case_when(Target_Churn == 1 ~ 'Yes', Target_Churn == 0 ~ 'No', TRUE ~ 'qc_check'),
    Retention      = case_when(Target_Retention == 1 ~ 'Yes', Target_Retention == 0 ~ 'No', TRUE ~ 'qc_check'),
    Campaign       = case_when(Target_Campaign == 1 ~ 'Yes', Target_Campaign == 0 ~ 'No', TRUE ~ 'qc_check'),
    Credit_Default = case_when(Has_Credit_Default == 1 ~ 'Yes', Has_Credit_Default == 0 ~ 'No', TRUE ~ 'qc_check')
  ) %>%
  # on retire les colonnes d'origine et les identifiants sans valeur prédictive
  select(-Target_Churn, -Target_Retention, -Target_Campaign, -Has_Credit_Default,
         -Branch_ID, -Ecobank_RIB_Account, -Bank_Name, -Last_Active_Date)


data_merge<-cbind(churn_data_discretized,churn_data_raw_not_num)



data_merge <- data_merge %>%
  select(-Customer_ID)

data_merge%>% head()



data_merge %>% glimpse()
