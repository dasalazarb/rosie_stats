library(readxl)
library(dplyr)
library(broom)
library(forcats)
library(gtsummary)
library(sandwich)
library(lmtest)
library(performance)
library(forcats)
library(tidyr)


df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

# ---- 1) preparar variables para el modelo ----
data <- df %>%
  dplyr::select(SC8_midpoint, # Health Complications: Pregnancy Loss (SC8_midpoint) - Discrete count
                PR1.2_baseline, # age
                Race_value, # race/ethnicity
                PR1.4_baseline, # Education
                # PR1.8_baseline, # Marital status
                PR1.10_baseline, # income
                # PR2.2, # Parenting status <=6 mo
                PR2.3, # pre-insurance
                PR2.4, # post-insurance
                # PR12.1_2, # depression
                PR15.1_baseline, # Rosie vs Book Club
                # PR11.1_baseline, # baseline prenatal visit?
                PR2.5, # first time parent
                SC3_baseline, 
                ID...1) %>%
  filter(!(is.na(SC8_midpoint) | SC8_midpoint == '999')) %>% 
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value  = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline  = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR15.1_baseline = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]), 
    PR2.5 = fct_drop(as.factor(PR2.5)) %>% fct_relevel(levels(.)[1]), 
    # SC3_baseline = fct_drop(as.factor(SC3_baseline)) %>% fct_relevel(levels(.)[1])
    # PR11.1_baseline = as.numeric(PR11.1_baseline)
  ) %>% 
  dplyr::rename(ID = ID...1, 
                age = PR1.2_baseline, # age
                race = Race_value, # race/ethnicity
                education = PR1.4_baseline, # Education
                # marital = PR1.8_baseline, # Marital status
                income = PR1.10_baseline, # income
                # parenting = PR2.2, # Parenting status <=6 mo
                pre_insurance = PR2.3, # pre-insurance
                post_insurance = PR2.4, # post-insurance
                # PR12.1_2, # depression
                treatment = PR15.1_baseline, # Rosie vs Book Club
                first_time_parent = PR2.5, 
                baseline_health_complications = SC3_baseline
                # base_prenatal_visits = PR11.1_baseline, # baseline prenatal visit?
  ) %>% 
  dplyr::mutate(treatment = case_when(treatment == 1 ~ "Book Club", 
                                      treatment == 2 ~ "Rosie", 
                                      TRUE ~ NA), 
                post_insurance_ = fct_lump_min(post_insurance, min = 10), 
                pre_insurance_ = fct_lump_min(pre_insurance, min = 10)) %>% 
  dplyr::distinct()


data$income = ifelse(data$income=='9999', NA, data$income)
get_mode <- function(x) {
  ux <- na.omit(unique(x))
  ux[which.max(tabulate(match(x, ux)))]
}

mode_cat <- get_mode(data$income)

data <- data %>% 
  mutate(income = replace_na(income, mode_cat), 
         income = fct_drop(as.factor(income)) %>% fct_relevel(levels(.)[1]))

head(data)
dim(data)

### (Rosie vs Book Club) vs SC8_midpoint
fit_p <- glm(SC8_midpoint ~ treatment, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + age + race + education + income + post_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + post_insurance_ + pre_insurance_, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + age + race + education + income + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))

## covariate (treatment + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + baseline_health_complications, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + age + race + education + income + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_health_complications, family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


#### STRATIFIED

### (Rosie vs Book Club) vs SC8_midpoint
fit_p <- glm(SC8_midpoint ~ treatment + first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))

## covariate (treatment + age + race + education + income + post_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ + 
               first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + post_insurance_ + pre_insurance_ + 
               first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + age + race + education + income + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_ + 
               first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))

## covariate (treatment + baseline_health_complications
fit_p <- glm(SC8_midpoint ~ treatment + baseline_health_complications + 
               first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))


## covariate (treatment + age + race + education + income + post_insurance_ + pre_insurance_)
fit_p <- glm(SC8_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_health_complications + 
               first_time_parent + (treatment * first_time_parent), family = poisson, data = data)
summary(fit_p)

exp(coef(fit_p))
exp(confint(fit_p))

