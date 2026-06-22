library(rlang)
library(haven)
library(dplyr)
library(xgboost)
library(ggplot2)
library(ranger)
library(caret)
library(Matrix)
library(ggpubr)
library(tidyr)
library(broom)

###########################################################
#################### Import raw data ######################
###########################################################

### Raw data extracted from QResearch and processed using Stata
### CRC cases matched to controls at 1:25 ratio, matched by sex, age and GP clinic

#Input sparse data (no MICE imputation)
model_cohort <- read.delim("main_cohort_lags.tsv")

### Or use MICE imputed cohort
model_cohort <- read.delim("main_cohort_lags_MICE.tsv")


###########################################################
################ Logistic Regression ######################
###########################################################


###### Different filtering options for logistic regression - choose ONE of the below ########

## LR cannot handle sparse data, so rows will be filtered for complete data


##################################### OPTION 1

### Look at lag 0 (0-5 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model (only lag0)
logit_mod <- glm(case_flag ~ hb_lag0 + platelet_lag0 + wbc_lag0 + mcv_lag0 +
             rectalbleed + abdopain + abdomass + bowelchange + diarrhea +
             appetiteloss + constipation + weightloss + tiredness + age +
             fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
           data = train_model_input,
           family = binomial(),
           weights = ifelse(train_model_input$case_flag == 1, 2, 1))


##################################### OPTION 2

### Look at lag 1 (6-11 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model (only lag1)
logit_mod <- glm(case_flag ~ hb_lag1 + platelet_lag1 + wbc_lag1 + mcv_lag1 +
                   rectalbleed_lag1 + abdopain_lag1 + abdomass_lag1 +
                   bowelchange_lag1 + diarrhea_lag1 + appetiteloss_lag1 + tiredness_lag1 +
                   constipation_lag1 + weightloss_lag1 + age +
                   fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
                 data = train_model_input,
                 family = binomial(),
                 weights = ifelse(train_model_input$case_flag == 1, 2, 1))


##################################### OPTION 3

### Look at lag 2 (12-17 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag2", "platelet_lag2", 
                                                              "wbc_lag2", "mcv_lag2")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model (only lag2)
logit_mod <- glm(case_flag ~ hb_lag2 + platelet_lag2 + wbc_lag2 + mcv_lag2 +
                   rectalbleed_lag2 + abdopain_lag2 + abdomass_lag2 +
                   bowelchange_lag2 + diarrhea_lag2 + appetiteloss_lag2 + tiredness_lag2 +
                   constipation_lag2 + weightloss_lag2 + age +
                   fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
                 data = train_model_input,
                 family = binomial(),
                 weights = ifelse(train_model_input$case_flag == 1, 2, 1))


##################################### OPTION 4

### Look at lag 3 (18-23 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag3", "platelet_lag3", 
                                                              "wbc_lag3", "mcv_lag3")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model (only lag3)
logit_mod <- glm(case_flag ~ hb_lag3 + platelet_lag3 + wbc_lag3 + mcv_lag3 +
                   rectalbleed_lag3 + abdopain_lag3 + abdomass_lag3 +
                   bowelchange_lag3 + diarrhea_lag3 + appetiteloss_lag3 + tiredness_lag3 +
                   constipation_lag3 + weightloss_lag3 + age +
                   fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
                 data = train_model_input,
                 family = binomial(),
                 weights = ifelse(train_model_input$case_flag == 1, 2, 1))


##################################### OPTION 5

### Look at lag 0 and 1 (0-12 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0", 
                                                              "hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model (only lag0)
logit_mod <- glm(case_flag ~ hb_lag0 + platelet_lag0 + wbc_lag0 + mcv_lag0 +
                   rectalbleed + abdopain + abdomass + bowelchange + diarrhea + 
                   appetiteloss + constipation + weightloss + tiredness + 
                   hb_lag1 + platelet_lag1 + wbc_lag1 + mcv_lag1 +
                   rectalbleed_lag1 + abdopain_lag1 + abdomass_lag1 +
                   bowelchange_lag1 + diarrhea_lag1 + appetiteloss_lag1 + tiredness_lag1 +
                   constipation_lag1 + weightloss_lag1 + age +
                   fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
                 data = train_model_input,
                 family = binomial(),
                 weights = ifelse(train_model_input$case_flag == 1, 2, 1))

##################################### OPTION 6

### Look at lags 0, 1, 2 and 3 (0-23 months) only for logistic regression
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0", 
                                                              "hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1",
                                                              "hb_lag2", "platelet_lag2", 
                                                              "wbc_lag2", "mcv_lag2",
                                                              "hb_lag3", "platelet_lag3", 
                                                              "wbc_lag3", "mcv_lag3")), is.na))
# Split training and testing
train_model_input <- model_input %>% filter(train_flag == 1)
test_model_input <- model_input %>% filter(train_flag == 0)

#Logistic regression model 
logit_mod <- glm(case_flag ~ hb_lag0 + platelet_lag0 + wbc_lag0 + mcv_lag0 +
                   rectalbleed + abdopain + bowelchange + diarrhea + constipation + weightloss +
                   abdomass + tiredness + appetiteloss +
                   hb_lag1 + platelet_lag1 + wbc_lag1 + mcv_lag1 +
                   rectalbleed_lag1 + abdopain_lag1 + bowelchange_lag1 + diarrhea_lag1 +
                   constipation_lag1 + weightloss_lag1 + abdomass_lag1 + tiredness_lag1 + appetiteloss_lag1 +
                   hb_lag2 + platelet_lag2 + wbc_lag2 + mcv_lag2 +
                   rectalbleed_lag2 + abdopain_lag2 + bowelchange_lag2 + diarrhea_lag2 +
                   constipation_lag2 + weightloss_lag2 + abdomass_lag2 + tiredness_lag2 + appetiteloss_lag2 +
                   hb_lag3 + platelet_lag3 + wbc_lag3 + mcv_lag3 +
                   rectalbleed_lag3 + abdopain_lag3 + bowelchange_lag3 + diarrhea_lag3 +
                   constipation_lag3 + weightloss_lag3 + abdomass_lag3 + tiredness_lag3 + appetiteloss_lag3 +
                   age + fh_anycancer + fh_crc + ethriskid + sex1 + crohns + UC,
                 data = train_model_input,
                 family = binomial(),
                 weights = ifelse(train_model_input$case_flag == 1, 2, 1))

##################################### 


####### Using one of the above options, extract LR model results:

### Predictions from model
preds <- predict(logit_mod, newdata = test_model_input, type = "response")

predicted_classes <- ifelse(preds > 0.05, 1, 0) ## Manually alter pred value based on risk dist plot

conf_mat <- confusionMatrix(factor(predicted_classes), factor(test_model_input$case_flag),
                            positive = "1")

conf_mat


### c-index
library(pROC)

test_model_input$pred_prob <- predict(logit_mod, newdata = test_model_input, type = "response")

roc_obj <- roc(test_model_input$case_flag, test_model_input$pred_prob, ci = TRUE)
auc(roc_obj)
ci.auc(roc_obj, conf.level = 0.95)

plot(roc_obj)


### Plot of risk score distribution
p <- wilcox.test(preds ~ test_model_input$case_flag)$p.value

df_bp <- data.frame(
  risk_score = preds,
  case_flag = as.factor(test_model_input$case_flag)
)

aggregate(risk_score ~ case_flag, data = df_bp, FUN = median)
aggregate(risk_score ~ case_flag, data = df_bp, FUN = sd)
aggregate(risk_score ~ case_flag, data = df_bp, FUN = mean)

ggplot(df_bp, aes(x = case_flag, y = risk_score, fill = case_flag)) +
  geom_violin(alpha = 0.6, trim = TRUE) +
  geom_boxplot(alpha = 0.6, width = 0.05, outlier.shape = NA) +
  stat_compare_means(comparisons = list(c("0", "1")), 
                     method = "wilcox.test",
                     label = "p.format",
                     label.y = 1) +
  scale_fill_manual(values = c("0" = "skyblue", "1" = "salmon")) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.1), minor_breaks = NULL) +
  theme_bw()




###########################################################
##################### XGBoost #############################
###########################################################


############ Select ONE of the filtering methods below: ###########


################################################ OPTION 1

### Look at lag 0 (0-5 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0")), is.na))

model_input <- model_input %>% 
  select("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0",
                    "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation",
                 "weightloss",  "tiredness", "abdomass", "appetiteloss", "age",
                    "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


################################################## OPTION 2

### Look at lags 0 and 1 (0-11 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0",
                                                              "hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1")), is.na))

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-1]$"),
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation","weightloss",
         "tiredness", "abdomass", "appetiteloss",
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|tiredness|
                 abdomass|appetiteloss)_lag1$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


################################################## OPTION 3

### Look at lags 0, 1, 2 and 3 (0-23 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                              "wbc_lag0", "mcv_lag0",
                                                              "hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1",
                                                              "hb_lag2", "platelet_lag2", 
                                                              "wbc_lag2", "mcv_lag2",
                                                              "hb_lag3", "platelet_lag3", 
                                                              "wbc_lag3", "mcv_lag3")), is.na))


model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation","weightloss",
         "tiredness", "abdomass", "appetiteloss",
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[1-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


################################################## OPTION 4

### Look at lag 1 (6-11 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag1", "platelet_lag1", 
                                                              "wbc_lag1", "mcv_lag1")), is.na))

model_input <- model_input %>% 
  select("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1",
         "rectalbleed_lag1", "abdopain_lag1", "bowelchange_lag1", "diarrhea_lag1", "constipation_lag1",
         "weightloss_lag1", "tiredness_lag1", "abdomass_lag1", "appetiteloss_lag1", "age",
         "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


################################################## OPTION 5

### Look at lag 2 (12-17 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag2", "platelet_lag2", 
                                                              "wbc_lag2", "mcv_lag2")), is.na))

model_input <- model_input %>% 
  select("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2",
         "rectalbleed_lag2", "abdopain_lag2", "bowelchange_lag2", "diarrhea_lag2", "constipation_lag2",
         "weightloss_lag2", "tiredness_lag2", "abdomass_lag2", "appetiteloss_lag2", "age",
         "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


################################################## OPTION 6

### Look at lag 3 (18-23 months) only for XGBoost
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag3", "platelet_lag3", 
                                                              "wbc_lag3", "mcv_lag3")), is.na))

model_input <- model_input %>% 
  select("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3",
         "rectalbleed_lag3", "abdopain_lag3", "bowelchange_lag3", "diarrhea_lag3", "constipation_lag3",
         "weightloss_lag3", "tiredness_lag3", "abdomass_lag3", "appetiteloss_lag3", "age",
         "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")





############### Final XGBoost models, again select ONE of these

########################### FBC + symtoms, with at least one set of FBCs in lag 0 (past 0-5 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation","weightloss",
         "tiredness", "abdomass", "appetiteloss",
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[1-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


########################### FBC + symtoms, with at least one set of FBCs in lags 0 and 1 (past 0-11 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.))
  )


model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation","weightloss",
         "tiredness", "abdomass", "appetiteloss",
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[1-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



########################### FBC + symtoms, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

#### THIS IS THE FINAL BEST MODEL ####

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )


model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation","weightloss",
         "tiredness", "abdomass", "appetiteloss",
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[1-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")




########################### FBC + symtoms + LFTs, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(albumin|bilirubin|ggt|alt)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[0-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



########################### FBC + symtoms + LFTs + ferritin + iron, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(albumin|bilirubin|ggt|alt|ferritin|ironlevel)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[0-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



########################### FBC + symtoms + LFTs + ferritin + iron + esr + crp, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(albumin|bilirubin|ggt|alt|ferritin|ironlevel|esr|crp)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[0-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



########################### FBC only, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(hb|platelet|wbc|mcv)_lag[0-3]$"),
         matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")


########################### Symptoms only, with at least one set of FBCs in lags 0, 1, 2 and 3 (past 0-23 months)

model_input <- model_cohort %>%
  filter(
    if_all(all_of(c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2")), ~ !is.na(.)) |
      if_all(all_of(c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3")), ~ !is.na(.))
  )

model_input <- model_input %>% 
  select(matches("^(alcoholintake|smoke_cat|bmi)_lag[0-3]$"),
         matches("^(rectalbleed|abdopain|bowelchange|diarrhea|constipation|weightloss|abdomass|
                 appetiteloss|tiredness)_lag[0-3]$"),
         "age", "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



  
########################################################  
### Run XGBoost, using ONE of above filtering methods
xgb_model_input <- model_input 

xgb_model_input <- xgb_model_input %>%
  mutate(across(where(is.ordered), ~ as.numeric(.)))


training_set_model_input <- xgb_model_input %>% filter(train_flag == 1)
testing_set_model_input <- xgb_model_input %>% filter(train_flag == 0)

#Prepare features for model, excluding CRC flag
training_set_model_input <- training_set_model_input %>% select(-uniq_patid, -half, -train_flag, -patid, -sha1)
testing_set_model_input <- testing_set_model_input %>% select(-uniq_patid, -half, -train_flag, -patid, -sha1)


train_matrix <- xgb.DMatrix(as.matrix(training_set_model_input[, setdiff(names(training_set_model_input), "case_flag")]),
                            label = training_set_model_input$case_flag)
test_matrix <- xgb.DMatrix(as.matrix(testing_set_model_input[, setdiff(names(testing_set_model_input), "case_flag")]),
                           label = testing_set_model_input$case_flag)


pos_count <- sum(training_set_model_input$case_flag == 1)
neg_count <- sum(training_set_model_input$case_flag == 0)
scale_pos_weight = neg_count / pos_count

scale_pos_weight

### Define model parameters
params <- list(
  objective = "binary:logistic",
  subsample = 0.8,
  eta = 0.01,
  lambda = 1,
  gamma = 1,
  colsample_bytree = 0.8,
  eval_metric = c("aucpr"),
  max_depth = 6,
  min_child_weight = 5,
  tree_method = "hist",
  scale_pos_weight = scale_pos_weight
)

set.seed(42)

# Train model with training data
xgb_model <- xgb.train(
  params = params,
  data = train_matrix,
  nrounds = 5000,
  watchlist = list(train = train_matrix, test = test_matrix),
  verbose = 1,
  early_stopping_rounds = 100
)


#Predict probabilities
preds <- predict(xgb_model, test_matrix)

predicted_classes <- ifelse(preds > 0.3, 1, 0) ## Manually set threshold based on risk distribution/conf matrix

conf_mat <- confusionMatrix(factor(predicted_classes), factor(testing_set_model_input$case_flag),
                            positive = "1")


conf_mat


#### c-index
library(pROC)

labels <- testing_set_model_input$case_flag
roc_obj <- roc(response = labels, predictor = preds, ci = TRUE)
as.numeric(auc(roc_obj))
ci.auc(roc_obj, conf.level = 0.95)


##### Visualise feature importance
importance <- xgb.importance(model = xgb_model)

imp_plot <- xgb.ggplot.importance(importance)

imp_plot + 
  theme(text = element_text(size=15), axis.text.y = element_text(size = 9, hjust = 1))



##### Visualize risk score distribution
p <- wilcox.test(preds ~ testing_set_model_input$case_flag)$p.value

df_bp <- data.frame(
  risk_score = preds,
  case_flag = as.factor(testing_set_model_input$case_flag)
)

aggregate(risk_score ~ case_flag, data = df_bp, FUN = median)
aggregate(risk_score ~ case_flag, data = df_bp, FUN = sd)
aggregate(risk_score ~ case_flag, data = df_bp, FUN = mean)

ggplot(df_bp, aes(x = case_flag, y = risk_score, fill = case_flag)) +
  geom_violin(alpha = 0.6, trim = TRUE) +
  geom_boxplot(alpha = 0.6, width = 0.05, outlier.shape = NA) +
  stat_compare_means(comparisons = list(c("0", "1")), 
                     method = "wilcox.test",
                     label = "p.format",
                     label.y = 1) +
  #geom_jitter(width = 0.01, alpha = 0.3, color = "black") +
  scale_fill_manual(values = c("0" = "skyblue", "1" = "salmon")) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.1), minor_breaks = NULL) +
  theme_bw()



###### SHAP plot

library(SHAPforxgboost)
library(data.table)

shap_values <- shap.prep(xgb_model = xgb_model,
                         X_train = as.matrix(training_set_model_input[, setdiff(names(training_set_model_input), "case_flag")]),
                         top_n = 50)

shap_values <- na.omit(shap_values)

shap.plot.summary(shap_beeswarm_values,
                  min_color_bound = "blue",
                  max_color_bound = "red",
                  dilute = 10)

shap.plot.summary(shap_values,
                  kind = "bar")



########################################
##### 5 fold cv and ROC curve plot #####
########################################

library(pROC)
set.seed(42)

dall <- train_matrix
y <- getinfo(dall, "label")

k <- 5

pos <- which(y == 1)
neg <- which(y == 0)

pos_folds <- split(sample(pos), rep(1:k, length.out = length(pos)))
neg_folds <- split(sample(neg), rep(1:k, length.out = length(neg)))

folds <- vector("list", k)
for (i in 1:k) folds[[i]] <- c(pos_folds[[i]], neg_folds[[i]])

### Define model parameters
params <- list(
  objective = "binary:logistic",
  subsample = 0.8,
  eta = 0.01,
  lambda = 1,
  gamma = 1,
  colsample_bytree = 0.8,
  eval_metric = c("aucpr"),
  max_depth = 6,
  min_child_weight = 5,
  tree_method = "hist",
  scale_pos_weight = scale_pos_weight
)


models <- vector("list", k)
preds <- vector("list", k)
rocs <- vector("list", k)
aucs <- vector("list", k)


for (i in 1:k) {
  test_idx <- folds[[i]]
  train_idx <- setdiff(seq_along(y), test_idx)
  
  dtrain <- slice(dall, train_idx)
  dtest <- slice(dall, test_idx)
  
  watch <- list(train = dtrain, valid = dtest)
  
  models[[i]] <-  xgb.train(
    params = params,
    data = dtrain,
    nrounds = 5000,
    watchlist = watch,
    verbose = 1,
    early_stopping_rounds = 100
  )
  
  preds[[i]] <- predict(models[[i]], dtest)
  rocs[[i]] <- roc(response = y[test_idx], predictor = preds[[i]])
  aucs[[i]] <- as.numeric(auc(rocs[[i]]))
}


cols = c("orange", "blue", "darkgreen", "purple", "red")

plot(rocs[[1]], col = cols[1], main = "5-Fold CV ROC Curves", lwd = 0.5, legacy.axes = TRUE)

if (k > 1){
  for(i in 2:k) plot(rocs[[i]], col = cols[i], add = TRUE)
}

legend(
  "bottomright",
  legend = paste0("Fold ", 1:k, " (AUC = ", sprintf("%.3f", aucs), ")"),
  bty = "n",
  col = cols,
  lwd = 2
)





###########################################################
##################### Other models ########################
###########################################################

library(lightgbm)
library(caret)
library(randomForest)
library(pROC)


### Look at lag 0 (0-5 months) only
model_input <- model_cohort %>% filter(!if_any(all_of(c("hb_lag0", "platelet_lag0", 
                                                        "wbc_lag0", "mcv_lag0")), is.na))

model_input <- model_input %>% 
  select("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0",
         "rectalbleed", "abdopain", "bowelchange", "diarrhea", "constipation",
         "weightloss",  "tiredness", "abdomass", "appetiteloss", "age",
         "fh_anycancer", "fh_crc", "ethriskid", "sex1", "crohns", "UC", "case_flag",
         "train_flag", "uniq_patid", "half", "patid", "sha1")



########################################################  

#Prep for any of the models below
model_input <- model_input %>%
  mutate(across(where(is.ordered), ~ as.numeric(.)))

training_set_model_input <- model_input %>% filter(train_flag == 1)
testing_set_model_input <- model_input %>% filter(train_flag == 0)

#Prepare features for model, excluding CRC flag
training_set_model_input  <- training_set_model_input %>% select(-uniq_patid, -half, -train_flag, -patid, -sha1)
testing_set_model_input <- testing_set_model_input %>% select(-uniq_patid, -half, -train_flag, -patid, -sha1)

train_x <- as.matrix(training_set_model_input[, setdiff(names(training_set_model_input), "case_flag")])
train_y <- training_set_model_input$case_flag

test_x <- as.matrix(testing_set_model_input[, setdiff(names(testing_set_model_input), "case_flag")])
test_y <- testing_set_model_input$case_flag

pos_count <- sum(train_y == 1)
neg_count <- sum(train_y == 0)
scale_pos_weight = neg_count / pos_count

scale_pos_weight




####################### lightGBM ##########################

lgb_train <- lgb.Dataset(
  data = train_x,
  label = train_y
)

lgb_test <- lgb.Dataset.create.valid(
  dataset = lgb_train,
  data = test_x,
  label = test_y
)


set.seed(42)

### Define model parameters (roughly equivalent to XGBoost)
params_lgb <- list(
  objective = "binary",
  metric = "auc",
  learning_rate = 0.08,
  max_depth = 7,
  num_leaves = 63,
  lamba_l2 = 1,
  min_data_in_leaf = 5,
  feature_fraction = 0.8,
  bagging_fraction = 0.8,
  bagging_freq = 1,
  scale_pos_weight = scale_pos_weight
)

lgb.model <- lgb.train(
  params = params_lgb,
  data = lgb_train,
  nrounds = 5000,
  valids = list(train = lgb_train, test = lgb_test),
  early_stopping_rounds = 100
)


#Predict probabilities
preds <- predict(lgb.model, test_x)

predicted_classes <- ifelse(preds > 0.35, 1, 0)

conf_mat <- confusionMatrix(factor(predicted_classes, levels = c(0,1)),
                            factor(test_y, levels = c(0,1)),
                            positive = "1")


conf_mat


#### c-index

labels_lgb <- testing_set_model_input$case_flag

roc_obj <- roc(response = labels_lgb,
               predictor = preds, 
               ci = TRUE)
as.numeric(auc(roc_obj))
ci.auc(roc_obj, conf.level = 0.95)






##################### RandomForest ########################

rf_model <- randomForest(
  x = train_x,
  y = train_y,
  ntree = 500,
  mtry = floor(sqrt(ncol(train_x))),
  nodesize = 5,
  classwt = c("0" = 1, "1" = scale_pos_weight),
  importance = TRUE,
  na.action = na.roughfix
)


#Predict probabilities
preds <- predict(rf_model, test_x)

predicted_classes <- ifelse(preds > 0.35, 1, 0)

conf_mat <- confusionMatrix(factor(predicted_classes, levels = c(0,1)),
                            factor(test_y, levels = c(0,1)),
                            positive = "1")


conf_mat


#### c-index

labels_rf <- testing_set_model_input$case_flag

roc_obj <- roc(response = labels_rf,
               predictor = preds, 
               ci = TRUE)
as.numeric(auc(roc_obj))
ci.auc(roc_obj, conf.level = 0.95)

