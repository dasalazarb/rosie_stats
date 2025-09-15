library(readxl)
library(dplyr)
library(nnet) ## regresión logística multinomial

df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

# ---- 1) preparar variables para el modelo ----
data <- df %>%
  dplyr::select(MP10.1_midpoint, # Mom Prenatal Visits (MP10.1_midpoint) - nominal variable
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
                PR11.1_baseline, # baseline prenatal visit?
                ID...1) %>%
  filter(!(is.na(MP10.1_midpoint) | MP10.1_midpoint == '999')) %>% 
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value  = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline  = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR15.1_baseline = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]), 
    PR11.1_baseline = as.numeric(PR11.1_baseline)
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
                base_prenatal_visits = PR11.1_baseline, # baseline prenatal visit?
                ) %>% 
  dplyr::mutate(MP10.1_midpoint = case_when(MP10.1_midpoint == "Other > please describe" | 
                                              MP10.1_midpoint == "I have an upcoming appointment for my first prenatal care visit" ~ "Other", 
                                            TRUE ~ MP10.1_midpoint), 
                treatment = case_when(treatment == 1 ~ "Book Club", 
                                      treatment == 2 ~ "Rosie", 
                                      TRUE ~ NA)) %>% 
  dplyr::distinct()


head(data)
dim(data)

### (Rosie vs Book Club) vs MP10.1_midpoint
table(data$MP10.1_midpoint, data$treatment)
fisher.test(table(data$MP10.1_midpoint, data$treatment))


## covariate (age, race, education, income, post-insurance)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
check_model(fit_lm)


## covariate (pre_insurance, post-insurance)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + post_insurance + pre_insurance, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
check_model(fit_rlm)


## covariate (base_prenatal_visits)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + base_prenatal_visits, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
check_model(fit_rlm)



## covariate (base_prenatal_visits)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance + pre_insurance + base_prenatal_visits, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
check_model(fit_rlm)