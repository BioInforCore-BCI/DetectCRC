library(broom)
library(tidyr)
library(ggplot2)
library(purrr)
library(forcats)
library(scales)
library(patchwork)

main_cohort <- read.delim("main_cohort_lags.tsv")


########################################
####### OR Plots ALL individual ########
########################################

#### lag 0 (0-5 months), FBC, ferritin, iron, LFTs, BMI, TC:HDL

blood_vars <- c("hb_lag0", "platelet_lag0", "wbc_lag0", "mcv_lag0",
                "ferritin_lag0", "ironlevel_lag0", "crp_lag0", "esr_lag0",
                "ggt_lag0", "alt_lag0", "bilirubin_lag0", "albumin_lag0",
                "bmi_lag0", "tsc_hdl_ratio_lag0")

or_df_log_lag0 <- map_df(blood_vars, \(v) {
  fml <- as.formula(paste0("case_flag ~ log(", v, " + 1) + age + sex1"))
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(grepl(v, term)) %>%
    mutate(
      blood_test = v,
      n = nobs(fit)
    )
})

or_df_log_lag0

label_map <- c(
  "log(hb_lag0 + 1)" = "Haemoglobin",
  "log(platelet_lag0 + 1)" = "Platelets", 
  "log(wbc_lag0 + 1)" = "WBC",
  "log(mcv_lag0 + 1)" = "MCV",
  "log(ferritin_lag0 + 1)" = "Ferritin",
  "log(ironlevel_lag0 + 1)" = "Iron level",
  "log(crp_lag0 + 1)" = "CRP",
  "log(esr_lag0 + 1)" = "ESR",
  "log(ggt_lag0 + 1)" = "GGT",
  "log(alt_lag0 + 1)" = "Alt",
  "log(bilirubin_lag0 + 1)" = "Bilirubin",
  "log(albumin_lag0 + 1)" = "Albumin",
  "log(bmi_lag0 + 1)" = "BMI",
  "log(tsc_hdl_ratio_lag0 + 1)" = "TC:HDL"
)

or_df_log_lag0 <- or_df_log_lag0 %>%
  mutate(
    blood_test = recode(term, !!!label_map),
    blood_test = fct_reorder(blood_test, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )

p_forest <- ggplot(or_df_log_lag0, aes(x = estimate, y = blood_test)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
             geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "0-5 Months Before Diagnosis"
  ) +
  scale_x_continuous(trans = 'log10') +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_log_lag0, aes(y = blood_test)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_log_lag0$blood_test)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_lag0 <- p_forest + p_panel + plot_layout(widths = c(4, 3))




#### lag 1 (6-11 months), FBC, ferritin, iron, LFTs, BMI, TC:HDL

blood_vars <- c("hb_lag1", "platelet_lag1", "wbc_lag1", "mcv_lag1",
                "ferritin_lag1", "ironlevel_lag1", "crp_lag1", "esr_lag1",
                 "alt_lag1", "bilirubin_lag1", "ggt_lag1", "albumin_lag1",
                "bmi_lag1", "tsc_hdl_ratio_lag1")

or_df_log_lag1 <- map_df(blood_vars, \(v) {
  fml <- as.formula(paste0("case_flag ~ log(", v, " + 1) + age + sex1"))
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(grepl(v, term)) %>%
    mutate(
      blood_test = v,
      n = nobs(fit)
    )
})

or_df_log_lag1

label_map <- c(
  "log(hb_lag1 + 1)" = "Haemoglobin",
  "log(platelet_lag1 + 1)" = "Platelets", 
  "log(wbc_lag1 + 1)" = "WBC",
  "log(mcv_lag1 + 1)" = "MCV",
  "log(ferritin_lag1 + 1)" = "Ferritin",
  "log(ironlevel_lag1 + 1)" = "Iron level",
  "log(crp_lag1 + 1)" = "CRP",
  "log(esr_lag1 + 1)" = "ESR",
  "log(alt_lag1 + 1)" = "Alt",
  "log(bilirubin_lag1 + 1)" = "Bilirubin",
  "log(ggt_lag1 + 1)" = "GGT",
  "log(albumin_lag1 + 1)" = "Albumin",
  "log(bmi_lag1 + 1)" = "BMI",
  "log(tsc_hdl_ratio_lag1 + 1)" = "TC:HDL"
)

or_df_log_lag1 <- or_df_log_lag1 %>%
  mutate(
    blood_test = recode(term, !!!label_map),
    blood_test = fct_reorder(blood_test, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )

p_forest <- ggplot(or_df_log_lag1, aes(x = estimate, y = blood_test)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "6-11 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_log_lag1, aes(y = blood_test)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_log_lag1$blood_test)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_lag1 <- p_forest + p_panel + plot_layout(widths = c(4, 3))



#### lag 2 (12-17 months), FBC, ferritin, iron, LFTs, BMI, TC:HDL

blood_vars <- c("hb_lag2", "platelet_lag2", "wbc_lag2", "mcv_lag2",
                "ferritin_lag2", "ironlevel_lag2", "crp_lag2", "esr_lag2",
                 "alt_lag2", "bilirubin_lag2", "ggt_lag2", "albumin_lag2",
                "bmi_lag2", "tsc_hdl_ratio_lag2")

or_df_log_lag2 <- map_df(blood_vars, \(v) {
  fml <- as.formula(paste0("case_flag ~ log(", v, " + 1) + age + sex1"))
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(grepl(v, term)) %>%
    mutate(
      blood_test = v,
      n = nobs(fit)
    )
})

or_df_log_lag2

label_map <- c(
  "log(hb_lag2 + 1)" = "Haemoglobin",
  "log(platelet_lag2 + 1)" = "Platelets", 
  "log(wbc_lag2 + 1)" = "WBC",
  "log(mcv_lag2 + 1)" = "MCV",
  "log(ferritin_lag2 + 1)" = "Ferritin",
  "log(ironlevel_lag2 + 1)" = "Iron level",
  "log(crp_lag2 + 1)" = "CRP",
  "log(esr_lag2 + 1)" = "ESR",
  "log(alt_lag2 + 1)" = "Alt",
  "log(bilirubin_lag2 + 1)" = "Bilirubin",
  "log(ggt_lag2 + 1)" = "GGT",
  "log(albumin_lag2 + 1)" = "Albumin",
  "log(bmi_lag2 + 1)" = "BMI",
  "log(tsc_hdl_ratio_lag2 + 1)" = "TC:HDL"
)

or_df_log_lag2 <- or_df_log_lag2 %>%
  mutate(
    blood_test = recode(term, !!!label_map),
    blood_test = fct_reorder(blood_test, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )

p_forest <- ggplot(or_df_log_lag2, aes(x = estimate, y = blood_test)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "12-17 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_log_lag2, aes(y = blood_test)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_log_lag2$blood_test)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_lag2 <- p_forest + p_panel + plot_layout(widths = c(4, 3))




#### lag 3 (18-23 months), FBC, ferritin, iron, LFTs, BMI, TC:HDL

blood_vars <- c("hb_lag3", "platelet_lag3", "wbc_lag3", "mcv_lag3",
                "ferritin_lag3", "ironlevel_lag3", "crp_lag3", "esr_lag3",
                 "alt_lag3", "bilirubin_lag3", "ggt_lag3", "albumin_lag3",
                "bmi_lag3", "tsc_hdl_ratio_lag3")

or_df_log_lag3 <- map_df(blood_vars, \(v) {
  fml <- as.formula(paste0("case_flag ~ log(", v, " + 1) + age + sex1"))
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(grepl(v, term)) %>%
    mutate(
      blood_test = v,
      n = nobs(fit)
    )
})

or_df_log_lag3

label_map <- c(
  "log(hb_lag3 + 1)" = "Haemoglobin",
  "log(platelet_lag3 + 1)" = "Platelets", 
  "log(wbc_lag3 + 1)" = "WBC",
  "log(mcv_lag3 + 1)" = "MCV",
  "log(ferritin_lag3 + 1)" = "Ferritin",
  "log(ironlevel_lag3 + 1)" = "Iron level",
  "log(crp_lag3 + 1)" = "CRP",
  "log(esr_lag3 + 1)" = "ESR",
  "log(alt_lag3 + 1)" = "Alt",
  "log(bilirubin_lag3 + 1)" = "Bilirubin",
  "log(ggt_lag3 + 1)" = "GGT",
  "log(albumin_lag3 + 1)" = "Albumin",
  "log(bmi_lag3 + 1)" = "BMI",
  "log(tsc_hdl_ratio_lag3 + 1)" = "TC:HDL"
)

or_df_log_lag3 <- or_df_log_lag3 %>%
  mutate(
    blood_test = recode(term, !!!label_map),
    blood_test = fct_reorder(blood_test, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )

p_forest <- ggplot(or_df_log_lag3, aes(x = estimate, y = blood_test)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "18-23 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_log_lag3, aes(y = blood_test)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_log_lag3$blood_test)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_lag3 <- p_forest + p_panel + plot_layout(widths = c(4, 3))



#############################################
####### OR Plots SYMPTOMS individual ########
#############################################

main_cohort <- model_cohort %>% filter(half == 1)

#### lag 0 (0-5 months), symptoms

symptom_vars <- c("abdopain", "abdomass", "appetiteloss", "backpain",
              "bowelchange", "constipation", "diarrhea", "rectalbleed", "tiredness", "weightloss")

symptom_labels <- c(
  abdopain = "Abdominal pain",
  abdomass = "Abdominal mass",
  appetiteloss = "Appetite loss",
  backpain = "Back pain",
  bowelchange = "Bowel change",
  constipation = "Constipation",
  diarrhea = "Diarrhea",
  rectalbleed = "Rectal bleed",
  tiredness = "Tiredness",
  weightloss = "Weight loss"
)

or_df_symp_lag0 <- map_df(symptom_vars, \(v) {
  fml <- reformulate(c(v, "age", "sex1"), response = "case_flag")
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term == v) %>%
    mutate(
      symptom = v,
      n = nobs(fit)
    )
}) %>%
  mutate(
    symptom = recode(symptom, !!!symptom_labels),
    symptom = reorder(symptom, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )


p_forest <- ggplot(or_df_symp_lag0, aes(x = estimate, y = symptom)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "0-5 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_symp_lag0, aes(y = symptom)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_symp_lag0$symptom)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_symp_lag0 <- p_forest + p_panel + plot_layout(widths = c(4, 3))


#### lag 1 (6-11 months), symptoms

symptom_vars <- c("abdopain_lag1", "abdomass_lag1", "appetiteloss_lag1", "backpain_lag1",
                  "bowelchange_lag1", "constipation_lag1", "diarrhea_lag1", "rectalbleed_lag1", "tiredness_lag1", "weightloss_lag1")

symptom_labels <- c(
  abdopain_lag1 = "Abdominal pain",
  abdomass_lag1 = "Abdominal mass",
  appetiteloss_lag1 = "Appetite loss",
  backpain_lag1 = "Back pain",
  bowelchange_lag1 = "Bowel change",
  constipation_lag1 = "Constipation",
  diarrhea_lag1 = "Diarrhea",
  rectalbleed_lag1 = "Rectal bleed",
  tiredness_lag1 = "Tiredness",
  weightloss_lag1 = "Weight loss"
)

or_df_symp_lag1 <- map_df(symptom_vars, \(v) {
  fml <- reformulate(c(v, "age", "sex1"), response = "case_flag")
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term == v) %>%
    mutate(
      symptom = v,
      n = nobs(fit)
    )
}) %>%
  mutate(
    symptom = recode(symptom, !!!symptom_labels),
    symptom = reorder(symptom, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )


p_forest <- ggplot(or_df_symp_lag1, aes(x = estimate, y = symptom)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "6-11 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_symp_lag1, aes(y = symptom)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_symp_lag1$symptom)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_symp_lag1 <- p_forest + p_panel + plot_layout(widths = c(4, 3))



#### lag 2 (12-17 months), symptoms

symptom_vars <- c("abdopain_lag2", "abdomass_lag2", "appetiteloss_lag2", "backpain_lag2",
                  "bowelchange_lag2", "constipation_lag2", "diarrhea_lag2",
                  "rectalbleed_lag2", "tiredness_lag2", "weightloss_lag2")

symptom_labels <- c(
  abdopain_lag2 = "Abdominal pain",
  abdomass_lag2 = "Abdominal mass",
  appetiteloss_lag2 = "Appetite loss",
  backpain_lag2 = "Back pain",
  bowelchange_lag2 = "Bowel change",
  constipation_lag2 = "Constipation",
  diarrhea_lag2 = "Diarrhea",
  rectalbleed_lag2 = "Rectal bleed",
  tiredness_lag2 = "Tiredness",
  weightloss_lag2 = "Weight loss"
)

or_df_symp_lag2 <- map_df(symptom_vars, \(v) {
  fml <- reformulate(c(v, "age", "sex1"), response = "case_flag")
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term == v) %>%
    mutate(
      symptom = v,
      n = nobs(fit)
    )
}) %>%
  mutate(
    symptom = recode(symptom, !!!symptom_labels),
    symptom = reorder(symptom, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )


p_forest <- ggplot(or_df_symp_lag2, aes(x = estimate, y = symptom)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "12-17 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_symp_lag2, aes(y = symptom)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_symp_lag2$symptom)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_symp_lag2 <- p_forest + p_panel + plot_layout(widths = c(4, 3))


#### lag 3 (18-23 months), symptoms

symptom_vars <- c("abdopain_lag3", "abdomass_lag3", "appetiteloss_lag3", "backpain_lag3",
                  "bowelchange_lag3", "constipation_lag3", "diarrhea_lag3",
                  "rectalbleed_lag3", "tiredness_lag3", "weightloss_lag3")

symptom_labels <- c(
  abdopain_lag3 = "Abdominal pain",
  abdomass_lag3 = "Abdominal mass",
  appetiteloss_lag3 = "Appetite loss",
  backpain_lag3 = "Back pain",
  bowelchange_lag3 = "Bowel change",
  constipation_lag3 = "Constipation",
  diarrhea_lag3 = "Diarrhea",
  rectalbleed_lag3 = "Rectal bleed",
  tiredness_lag3 = "Tiredness",
  weightloss_lag3 = "Weight loss"
)

or_df_symp_lag3 <- map_df(symptom_vars, \(v) {
  fml <- reformulate(c(v, "age", "sex1"), response = "case_flag")
  fit <- glm(fml, data = main_cohort, family = binomial())
  
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term == v) %>%
    mutate(
      symptom = v,
      n = nobs(fit)
    )
}) %>%
  mutate(
    symptom = recode(symptom, !!!symptom_labels),
    symptom = reorder(symptom, estimate),
    label_right = sprintf(
      "%.2f (%.2f-%.2f) Pval: %s",
      estimate, 
      conf.low,
      conf.high,
      scales::pvalue(p.value, accuracy = 0.001)
    )
  )


p_forest <- ggplot(or_df_symp_lag3, aes(x = estimate, y = symptom)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0) +
  labs(
    x = "Adjusted Odds Ratio",
    y = NULL,
    title = "18-23 Months Before Diagnosis"
  ) +
  xlim(0, 15) +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 16),
        axis.text.x = element_text(size = 14))

p_panel <- ggplot(or_df_symp_lag3, aes(y = symptom)) +
  geom_text(
    aes(x = 1, label = label_right),
    hjust = 1,
    size = 3.5
  ) +
  scale_y_discrete(limits = levels(or_df_symp_lag3$symptom)) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  theme_void()

or_symp_lag3 <- p_forest + p_panel + plot_layout(widths = c(4, 3))
