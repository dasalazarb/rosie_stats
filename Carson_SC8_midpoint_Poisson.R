library(readxl)
library(dplyr)
library(broom)
library(forcats)
library(gtsummary)
library(sandwich)
library(lmtest)
library(performance)
library(tidyr)

# Cargar funciones auxiliares
source("/Users/salazarda/Documents/rosie/Rosie stats/utils.R")

# ---- Datos ----
df <- read_excel(
  "/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx",
  sheet = "finalanaytic_base_mid_user_act",
  skip = 1
)

# ---- 1) preparar variables para el modelo ----
data <- df %>%
  dplyr::select(
    SC8_midpoint,          # Health Complications: Pregnancy Loss (SC8_midpoint) - conteo
    PR1.2_baseline,        # age
    Race_value,            # race/ethnicity
    PR1.4_baseline,        # education
    PR1.10_baseline,       # income
    PR2.3,                 # pre-insurance
    PR2.4,                 # post-insurance
    PR15.1_baseline,       # Rosie vs Book Club (treatment)
    PR2.5,                 # first_time_parent
    SC3_baseline, 
    ID...1
  ) %>%
  filter(!(is.na(SC8_midpoint) | SC8_midpoint == '999')) %>%
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value          = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline      = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline     = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3               = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]),
    PR2.4               = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]),
    PR15.1_baseline     = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.5               = fct_drop(as.factor(PR2.5)) %>% fct_relevel(levels(.)[1])
  ) %>%
  dplyr::rename(
    ID                          = ID...1,
    age                         = PR1.2_baseline,
    race                        = Race_value,
    education                   = PR1.4_baseline,
    income                      = PR1.10_baseline,
    pre_insurance               = PR2.3,
    post_insurance              = PR2.4,
    treatment                   = PR15.1_baseline,   # Rosie vs Book Club
    first_time_parent           = PR2.5,
    baseline_health_complications = SC3_baseline
  ) %>%
  dplyr::mutate(
    treatment = dplyr::case_when(
      treatment == 1 ~ "Book Club",
      treatment == 2 ~ "Rosie",
      TRUE ~ NA_character_
    ),
    post_insurance_ = fct_lump_min(post_insurance, min = 10),
    pre_insurance_  = fct_lump_min(pre_insurance,  min = 10)
  ) %>%
  dplyr::distinct()

# ---- Imputación simple para income (moda) ----
data$income <- ifelse(data$income == '9999', NA, data$income)

get_mode <- function(x) {
  ux <- na.omit(unique(x))
  ux[which.max(tabulate(match(x, ux)))]
}

mode_cat <- get_mode(data$income)

data <- data %>%
  mutate(
    income = replace_na(income, mode_cat),
    income = fct_drop(as.factor(income)) %>% fct_relevel(levels(.)[1])
  )

# (opcional) vistazo rápido
head(data)
dim(data)

# ---- Modelos Poisson (no estratificados) ----

# 1) treatment solo
fit_p <- glm(SC8_midpoint ~ treatment, family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 2) treatment + age + race + education + income + post_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 3) treatment + post_insurance_ + pre_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + post_insurance_ + pre_insurance_,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 4) treatment + age + race + education + income + post_insurance_ + pre_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income +
               post_insurance_ + pre_insurance_,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 5) treatment + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + baseline_health_complications,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 6) treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income +
               post_insurance_ + pre_insurance_ + baseline_health_complications,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# ---- Estratificados / interacción con first_time_parent ----
# 1) treatment solo
fit_p <- glm(SC8_midpoint ~ treatment + first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))

# 2) treatment + age + race + education + income + post_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ +
               first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))

# 3) treatment + post_insurance_ + pre_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + post_insurance_ + pre_insurance_ +
               first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))

# 4) treatment + age + race + education + income + post_insurance_ + pre_insurance_
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income +
               post_insurance_ + pre_insurance_ +
               first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))

# 5) treatment + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + baseline_health_complications +
               first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))

# 6) treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income +
               post_insurance_ + pre_insurance_ + baseline_health_complications +
               first_time_parent + (treatment * first_time_parent),
             family = poisson, data = data)
summary(fit_p)
exp(coef(modelo))
exp(confint(modelo))
