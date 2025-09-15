library(readxl)
library(dplyr)
library(forcats)
library(tidyr)

# Cargar funciones auxiliares
source("/Users/salazarda/Documents/rosie/Rosie stats/utils.R")

# ---- Carga de datos ----
df <- read_excel(
  "/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx",
  sheet = "finalanaytic_base_mid_user_act",
  skip = 1
)

# ---- Preparación de variables ----
data <- df %>% 
  dplyr::select(
    SC5_midpoint,          # outcome (conteo)
    PR1.2_baseline,        # edad
    Race_value,            # raza/etnia
    PR1.4_baseline,        # educación
    PR1.10_baseline,       # ingresos
    PR2.3,                 # pre-insurance
    PR2.4,                 # post-insurance
    PR15.1_baseline,       # tratamiento (Rosie vs Book Club)
    PR2.5,                 # primerx madre/padre
    SC3_baseline,
    SC5_baseline,
    ID...1
  ) %>%
  filter(!(is.na(SC5_midpoint) | SC5_midpoint == 999 | SC5_midpoint == "999")) %>%
  mutate(
    PR1.2_baseline = as.numeric(PR1.2_baseline),
    Race_value         = fct_drop(as.factor(Race_value))        %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline     = fct_drop(as.factor(PR1.4_baseline))    %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline    = fct_drop(as.factor(PR1.10_baseline))   %>% fct_relevel(levels(.)[1]),
    PR2.3              = fct_drop(as.factor(PR2.3))             %>% fct_relevel(levels(.)[1]),
    PR2.4              = fct_drop(as.factor(PR2.4))             %>% fct_relevel(levels(.)[1]),
    PR15.1_baseline    = fct_drop(as.factor(PR15.1_baseline))   %>% fct_relevel(levels(.)[1]),
    PR2.5              = fct_drop(as.factor(PR2.5))             %>% fct_relevel(levels(.)[1])
  ) %>%
  dplyr::rename(
    ID                         = ID...1,
    age                        = PR1.2_baseline,
    race                       = Race_value,
    education                  = PR1.4_baseline,
    income                     = PR1.10_baseline,
    pre_insurance              = PR2.3,
    post_insurance             = PR2.4,
    treatment                  = PR15.1_baseline,
    first_time_parent          = PR2.5,
    baseline_health_complications = SC3_baseline,
    baseline_mom_visits        = SC5_baseline
  ) %>%
  mutate(
    treatment = dplyr::recode(as.character(treatment),
                              `1` = "Book Club",
                              `2` = "Rosie",
                              .default = NA_character_),
    post_insurance_ = forcats::fct_lump_min(post_insurance, min = 10)
  ) %>%
  distinct()

# ---- Limpieza de ingreso (reemplazo de '9999' por NA y mode-impute) ----
data$income <- ifelse(data$income == "9999", NA, data$income)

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

# Chequeos rápidos
head(data)
dim(data)

# ---- Modelos Poisson ----
# 1) treatment solo
fit_p <- glm(SC5_midpoint ~ treatment, family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 2) Ajustado: treatment + age + race + education + income + post_insurance_
fit_p <- glm(SC5_midpoint ~ treatment + age + race + education + income + post_insurance_,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 3) Ajustado: treatment + baseline_mom_visits
fit_p <- glm(SC5_midpoint ~ treatment + baseline_mom_visits,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# 4) Ajustado completo: + baseline_mom_visits
fit_p <- glm(SC5_midpoint ~ treatment + age + race + education + income + post_insurance_ + baseline_mom_visits,
             family = poisson, data = data)
extract_results(fit_p, term = "treatmentRosie")

# ---- Estratificados / interacción con first_time_parent ----
# 5) treatment * first_time_parent
fit_p <- glm(SC5_midpoint ~ treatment + first_time_parent + treatment:first_time_parent,
             family = poisson, data = data)

summary(fit_p)
exp(coef(fit_p))
exp(confint(fit_p))

# 6) Ajustado amplio + interacción
fit_p <- glm(SC5_midpoint ~ treatment + age + race + education + income + post_insurance_ +
               first_time_parent + treatment:first_time_parent,
             family = poisson, data = data)

summary(fit_p)
exp(coef(fit_p))
exp(confint(fit_p))

# 7) + baseline_mom_visits
fit_p <- glm(SC5_midpoint ~ treatment + baseline_mom_visits +
               first_time_parent + treatment:first_time_parent,
             family = poisson, data = data)

summary(fit_p)
exp(coef(fit_p))
exp(confint(fit_p))

# 8) Completo + interacción
fit_p <- glm(SC5_midpoint ~ treatment + age + race + education + income + post_insurance_ + baseline_mom_visits +
               first_time_parent + treatment:first_time_parent,
             family = poisson, data = data)

summary(fit_p)
exp(coef(fit_p))
exp(confint(fit_p))

