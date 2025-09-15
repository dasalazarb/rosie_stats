library(readxl)
library(dplyr)
library(nnet) ## regresión logística multinomial
library(forcats)

df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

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
                PR11.1_baseline, # pregnat vs no pregnat at baseline
                PR2.5, # first time parent
                ID...1) %>%
  filter(!(is.na(MP10.1_midpoint) | MP10.1_midpoint == '999.0')) %>% 
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value  = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline  = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR15.1_baseline = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]), 
    PR11.1_baseline = fct_drop(as.factor(PR11.1_baseline)) %>% fct_relevel(levels(.)[1]), 
    PR2.5 = fct_drop(as.factor(PR2.5)) %>% fct_relevel(levels(.)[1])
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
                baseline_prenatal_visit = PR11.1_baseline, 
                first_time_parent = PR2.5
                ) %>% 
  dplyr::mutate(MP10.1_midpoint = case_when(MP10.1_midpoint == "Other > please describe" | 
                                              MP10.1_midpoint == "I have an upcoming appointment for my first prenatal care visit" ~ "Other", 
                                            MP10.1_midpoint == 'Between 14 and 26 weeks' | MP10.1_midpoint == '27 weeks or later' ~ 'Between 14 and more than 27 weeks', 
                                            TRUE ~ MP10.1_midpoint), 
                treatment = case_when(treatment == 1 ~ "Book Club", 
                                      treatment == 2 ~ "Rosie", 
                                      TRUE ~ NA),
                income = as.factor(income), 
                post_insurance_ = fct_lump_min(post_insurance, min = 10), 
                pre_insurance_ = fct_lump_min(pre_insurance, min = 10), 
                MP10.1_midpoint = fct_drop(as.factor(MP10.1_midpoint)) %>% fct_relevel("Between 14 and more than 27 weeks"), 
                baseline_prenatal_visit = fct_drop(as.factor(baseline_prenatal_visit)) %>% fct_relevel(levels(.)[1])) %>% 
  dplyr::distinct()


head(data)
dim(data)


data$income = ifelse(data$income=='9999', NA, data$income)
get_mode <- function(x) {
  ux <- na.omit(unique(x))
  ux[which.max(tabulate(match(x, ux)))]
}

mode_cat <- get_mode(data$income)

data <- data %>% 
  mutate(income = replace_na(income, mode_cat), 
         income = fct_drop(as.factor(income)) %>% fct_relevel(levels(.)[1]))




### (Rosie vs Book Club) vs MP10.1_midpoint
table(data$MP10.1_midpoint, data$treatment)
fisher.test(table(data$MP10.1_midpoint, data$treatment))


## covariate (age, race, education, income, post-insurance_)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance_, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
AIC(fit_rlm)
# check_model(fit_rlm)


## covariate (pre_insurance_ + post-insurance_)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + post_insurance_ + pre_insurance_, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
# check_model(fit_rlm)


## covariate (baseline_prenatal_visit)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + baseline_prenatal_visit, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
# check_model(fit_rlm)


## covariate (age, race, education, income, post-insurance_, pre_insurance_, baseline_prenatal_visit)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_prenatal_visit, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
# check_model(fit_rlm)




### STRATIFIED

## covariate (age, race, education, income, post-insurance_)
fit_rlm <- multinom(MP10.1_midpoint ~ treatment + first_time_parent, data = data)
summary(fit_rlm)

exp(coef(fit_rlm))
exp(confint(fit_rlm))
AIC(fit_rlm)
# check_model(fit_rlm)

## covariate (age, race, education, income, post-insurance_)
library(brglm2)
fit_br <- brmultinom(MP10.1_midpoint ~ treatment + age + race + 
                       education + income + post_insurance_ + first_time_parent + (first_time_parent * treatment), 
                     data = data, type = "AS_mean")
summary(fit_br)


## covariate (pre_insurance_ + post-insurance_)
fit_br <- brmultinom(MP10.1_midpoint ~ treatment + post_insurance_ + pre_insurance_ + 
                       first_time_parent + (first_time_parent * treatment), , data = data, type = "AS_mean")
summary(fit_br)


## covariate (baseline_prenatal_visit)
fit_br <- brmultinom(MP10.1_midpoint ~ treatment + baseline_prenatal_visit + 
                       first_time_parent + (first_time_parent * treatment), , data = data, type = "AS_mean")
summary(fit_br)


## covariate (age, race, education, income, post-insurance_, pre_insurance_, baseline_prenatal_visit)
fit_rlm <- brmultinom(MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_prenatal_visit + 
                        first_time_parent + (first_time_parent * treatment), data = data, type = "AS_mean")
summary(fit_rlm)
