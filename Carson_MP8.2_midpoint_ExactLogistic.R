library(readxl)
library(dplyr)
library(forcats)
library(survival)

data <- read_xlsx('/Users/salazarda/Downloads/Midpoint_well_baby_ratio_and_er_visits_HM.xlsx')

# data['age_at_baseline_hours'] <- ((data['EndDate_midpoint'] - data['final_baby_birthday']) / 24)

df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged-2.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

# ---- 1) preparar variables para el modelo ----
df <- df %>%
  dplyr::select(MP8.2_midpoint, # Health Complications: Pregnancy Loss (SC8_midpoint) - Discrete count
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
                PR2.1_baseline, # Pregnant at baseline
                PR2.5, 
                # PR11.1_baseline, # baseline prenatal visit?
                ID...1) %>%
  filter(!(is.na(MP8.2_midpoint) | MP8.2_midpoint == '999.0')) %>% 
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value  = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline  = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR15.1_baseline = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.5 = fct_drop(as.factor(PR2.5)) %>% fct_relevel(levels(.)[1])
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
                pregnant_at_baseline_status = PR2.1_baseline,
                first_time_parent = PR2.5
                # base_prenatal_visits = PR11.1_baseline, # baseline prenatal visit?
  ) %>% 
  dplyr::mutate(treatment = case_when(treatment == 1 ~ "Book Club", 
                                      treatment == 2 ~ "Rosie", 
                                      TRUE ~ NA),
                treatment = factor(treatment)
  ) %>% 
  dplyr::distinct() %>% 
  dplyr::left_join(data, by='ID') %>% 
  mutate(censor_MP8.2_midpoint_numeric = ifelse(MP8.2_midpoint == 'I am still breastfeeding/pumping breast milk', 0, 1),
         MP8.2_midpoint_numeric = case_when(MP8.2_midpoint == '1 month old' ~ 1, 
                                            MP8.2_midpoint == '1 week old' ~ 0.25, 
                                            MP8.2_midpoint == '2 months old' ~ 2,
                                            MP8.2_midpoint == '2 weeks old' ~ 0.5,
                                            MP8.2_midpoint == '3 months old' ~ 3,
                                            MP8.2_midpoint == '3 weeks old' ~ 0.75,
                                            MP8.2_midpoint == '4 months old' ~ 4,
                                            MP8.2_midpoint == '5 months old' ~ 5,
                                            MP8.2_midpoint == '6 months old' ~ 6,
                                            MP8.2_midpoint == 'I am still breastfeeding/pumping breast milk' ~ as.numeric(final_baby_age_at_midpoint_months), 
                                            TRUE ~ NA
         ), 
         MP8.2_midpoint_categoric = case_when(MP8.2_midpoint_numeric <= 6 ~ '<=6mo', 
                                              MP8.2_midpoint_numeric > 6 ~ '>6mo',
                                              TRUE ~ NA),
         MP8.2_midpoint_categoric = as.factor(MP8.2_midpoint_categoric),
         income = ifelse(income %in% c(9999, 99999), NA, income), 
         income = ifelse(is.na(income), median(income, na.rm = TRUE), income), 
         income = as.factor(income),
         income = fct_drop(as.factor(income)) %>% fct_relevel(levels(.)[1]),
         post_insurance_ = fct_lump_min(post_insurance, min = 10), 
         pre_insurance_ = fct_lump_min(pre_insurance, min = 10))

# df$MP8.2_midpoint_categoric <- relevel(df$MP8.2_midpoint_categoric, ref = ">6mo")
head(df)
dim(df)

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
table(df$MP8.2_midpoint_categoric, df$treatment)
chisq.test(table(df$MP8.2_midpoint_categoric, df$treatment))


## covariate (age, race, education, income, post-insurance_)
fit_firth <- logistf(MP8.2_midpoint_categoric ~ treatment + age + race + education + income + post_insurance_, data = df)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.2_midpoint_categoric ~ treatment + age + race + education + income + post_insurance_, family = binomial, data = df)
AIC(fit_p)


# fit_rlm <- multinom(MP8.2_midpoint ~ treatment + age + race + education + income + post_insurance, data = data)
# summary(fit_rlm)
# 
# exp(coef(fit_rlm))
# exp(confint(fit_rlm))


## covariate (treatment + pregnant_at_baseline_status)
fit_firth <- logistf(MP8.2_midpoint_categoric ~ treatment + pregnant_at_baseline_status, data = df)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.2_midpoint_categoric ~ treatment + pregnant_at_baseline_status, family = binomial, data = df)
AIC(fit_p)


# fit_rlm <- multinom(MP8.2_midpoint ~ treatment + pregnant_at_baseline_status, data = data)
# summary(fit_rlm)
# 
# exp(coef(fit_rlm))
# exp(confint(fit_rlm))


## covariate (age, race, education, income, post-insurance, pre_insurance, pregnant_at_baseline_status)
fit_firth <- logistf(MP8.2_midpoint_categoric ~ treatment + age + race + education + income + post_insurance_ + pregnant_at_baseline_status, data = df)
summary(fit_firth)

exp(confint(fit_firth))
exp(coef(fit_firth))

fit_p <- glm(MP8.2_midpoint_categoric ~ treatment + age + race + education + income + post_insurance_ + pregnant_at_baseline_status, family = binomial, data = df)
AIC(fit_p)


# fit_rlm <- multinom(MP8.2_midpoint ~ treatment + age + race + education + income + post_insurance + pregnant_at_baseline_status, data = data)
# summary(fit_rlm)
# 
# exp(coef(fit_rlm))
# exp(confint(fit_rlm))
# check_model(fit_rlm)