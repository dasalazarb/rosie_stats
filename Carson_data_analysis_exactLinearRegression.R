library(readxl)
library(dplyr)
library(logistf)

df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

# ---- 1) preparar variables para el modelo ----
data <- df %>%
  dplyr::select(MP8.1_midpoint, # Health Complications: Pregnancy Loss (SC8_midpoint) - Discrete count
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
                PR2.5, # First Time Parent Status
                # PR11.1_baseline, # baseline prenatal visit?
                ID...1) %>%
  filter(!(is.na(MP8.1_midpoint) | MP8.1_midpoint == '999')) %>% 
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value  = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline  = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR15.1_baseline = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]), 
    MP8.1_midpoint = fct_drop(as.factor(MP8.1_midpoint)) %>% fct_relevel(levels(.)[1])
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
                first_time_parent_status = PR2.5,
                # base_prenatal_visits = PR11.1_baseline, # baseline prenatal visit?
  ) %>% 
  dplyr::mutate(treatment = case_when(treatment == 1 ~ "Book Club", 
                                      treatment == 2 ~ "Rosie", 
                                      TRUE ~ NA)) %>% 
  dplyr::distinct()


head(data)
dim(data)

### (Rosie vs Book Club) vs SC8_midpoint
table(data$MP8.1_midpoint, data$treatment)
chisq.test(table(data$MP8.1_midpoint, data$treatment))


## covariate (treatment + age + race + education + income + post_insurance)
fit_firth <- logistf(MP8.1_midpoint ~ treatment + age + race + education + income + post_insurance, data = data)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.1_midpoint ~ treatment + age + race + education + income + post_insurance, family = binomial, data = data)
AIC(fit_p)


## covariate (treatment + first_time_parent_status)
fit_firth <- logistf(MP8.1_midpoint ~ treatment + first_time_parent_status, data = data)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.1_midpoint ~ treatment + first_time_parent_status, family = binomial, data = data)
AIC(fit_p)


## covariate (treatment + age + race + education + income + post_insurance + first_time_parent_status)
fit_firth <- logistf(MP8.1_midpoint ~ treatment + age + race + education + income + post_insurance + first_time_parent_status, data = data)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.1_midpoint ~ treatment + age + race + education + income + post_insurance + first_time_parent_status, family = binomial, data = data)
AIC(fit_p)
