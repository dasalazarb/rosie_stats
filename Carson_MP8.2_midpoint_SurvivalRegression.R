library(readxl)
library(dplyr)
library(forcats)
library(survival)

data <- read_xlsx('/Users/salazarda/Downloads/Midpoint_well_baby_ratio_and_er_visits_HM.xlsx')

# data['age_at_baseline_hours'] <- ((data['EndDate_midpoint'] - data['final_baby_birthday']) / 24)

df <- read_excel("/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx", sheet = "finalanaytic_base_mid_user_act",skip = 1)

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
                # PR11.1_baseline, # baseline prenatal visit?
                PR2.5, # first time parent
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
         income = ifelse(income %in% c(9999, 99999), NA, income), 
         income = ifelse(is.na(income), median(income, na.rm = TRUE), income), 
         income = as.factor(income),
         income = fct_drop(as.factor(income)) %>% fct_relevel(levels(.)[1]),
         post_insurance_ = fct_lump_min(post_insurance, min = 10), 
         pre_insurance_ = fct_lump_min(pre_insurance, min = 10))

df %>% 
  dplyr::select(MP8.2_midpoint, MP8.2_midpoint_numeric, censor_MP8.2_midpoint_numeric, treatment, ID) %>% filter(MP8.2_midpoint_numeric > 6)

df %>% 
  dplyr::select(MP8.2_midpoint, MP8.2_midpoint_numeric, censor_MP8.2_midpoint_numeric, treatment, ID) %>% filter(MP8.2_midpoint == 'I am still breastfeeding/pumping breast milk')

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



colSums(is.na(df %>% dplyr::select(MP8.2_midpoint, age, race, education, income, post_insurance_, treatment, pregnant_at_baseline_status))) / dim(df)[1]
library(naniar)
vis_miss(df %>% dplyr::select(MP8.2_midpoint, age, race, education, income, post_insurance, treatment, pregnant_at_baseline_status))



### SURVIVAL MODEL
surv_obj <- Surv(time = df$MP8.2_midpoint_numeric, event = df$censor_MP8.2_midpoint_numeric)

### (Rosie vs Book Club) vs MP10.1_midpoint
cox_model <- coxph(surv_obj ~ treatment, data = df)

summary(cox_model)

# KM por grupo de tratamiento
fit_km <- survfit(surv_obj ~ treatment, data = df)

plot(fit_km, xlab = "Time", ylab = "Survival",
     lwd = 2, mark.time = TRUE, conf.int = TRUE, col = 1:2)
legend("bottomleft", legend = levels(df$treatment),
       lwd = 2, col = 1:2, bty = "n")

# Prueba log-rank 
survdiff(surv_obj ~ treatment, data = df)



## covariate (treatment + age + education + income + post_insurance)
cox_model <- coxph(surv_obj ~ treatment + age + education + income + post_insurance_, data = df)
summary(cox_model)


## covariate (treatment + pregnant_at_baseline_status)
cox_model <- coxph(surv_obj ~ treatment + pregnant_at_baseline_status, data = df)
summary(cox_model)


## covariate (treatment + age + education + income + post_insurance + pregnant_at_baseline_status)
cox_model <- coxph(surv_obj ~ treatment + age + education + income + post_insurance_ + pregnant_at_baseline_status, data = df)
summary(cox_model)




#### STRATIFIED
surv_obj <- Surv(time = df$MP8.2_midpoint_numeric, event = df$censor_MP8.2_midpoint_numeric)

## covariate (treatment)
cox_model <- coxph(surv_obj ~ treatment + first_time_parent + (first_time_parent * treatment), data = df)
summary(cox_model)


## covariate (treatment + age + education + income + post_insurance)
cox_model <- coxph(surv_obj ~ treatment + age + education + income + post_insurance_ + 
                     first_time_parent + (first_time_parent * treatment), data = df)
summary(cox_model)


## covariate (treatment + pregnant_at_baseline_status)
cox_model <- coxph(surv_obj ~ treatment + pregnant_at_baseline_status + 
                     first_time_parent + (first_time_parent * treatment), data = df)
summary(cox_model)


## covariate (treatment + age + education + income + post_insurance + pregnant_at_baseline_status)
cox_model <- coxph(surv_obj ~ treatment + age + education + income + post_insurance_ + pregnant_at_baseline_status + 
                     first_time_parent + (first_time_parent * treatment), data = df)
summary(cox_model)
