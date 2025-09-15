library(readxl)
library(dplyr)
library(forcats)
library(tidyr)
library(nnet)     # regresión logística multinomial
library(brglm2)   # multinomial con corrección de sesgo
library(broom)    # para ordenar resultados

# ---- Datos ----
df <- read_excel(
  "/Users/salazarda/Downloads/Final Data Analytic Merged-3.xlsx",
  sheet = "finalanaytic_base_mid_user_act",
  skip = 1
)

# ---- 1) preparar variables para el modelo ----
data <- df %>%
  dplyr::select(
    MP10.1_midpoint,        # Mom Prenatal Visits (nominal)
    PR1.2_baseline,         # age
    Race_value,             # race/ethnicity
    PR1.4_baseline,         # education
    PR1.10_baseline,        # income
    PR2.3,                  # pre-insurance
    PR2.4,                  # post-insurance
    PR15.1_baseline,        # treatment (Rosie vs Book Club)
    PR11.1_baseline,        # baseline prenatal visit (pregnant vs no)
    PR2.5,                  # first time parent
    ID...1
  ) %>%
  filter(!(is.na(MP10.1_midpoint) | MP10.1_midpoint == "999.0")) %>%
  mutate(
    PR1.2_baseline   = as.numeric(PR1.2_baseline),
    Race_value       = fct_drop(as.factor(Race_value)) %>% fct_relevel(levels(.)[1]),
    PR1.4_baseline   = fct_drop(as.factor(PR1.4_baseline)) %>% fct_relevel(levels(.)[1]),
    PR1.10_baseline  = fct_drop(as.factor(PR1.10_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.3            = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]),
    PR2.4            = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]),
    PR15.1_baseline  = fct_drop(as.factor(PR15.1_baseline)) %>% fct_relevel(levels(.)[1]),
    PR11.1_baseline  = fct_drop(as.factor(PR11.1_baseline)) %>% fct_relevel(levels(.)[1]),
    PR2.5            = fct_drop(as.factor(PR2.5)) %>% fct_relevel(levels(.)[1])
  ) %>%
  dplyr::rename(
    ID                      = ID...1,
    age                     = PR1.2_baseline,
    race                    = Race_value,
    education               = PR1.4_baseline,
    income                  = PR1.10_baseline,
    pre_insurance           = PR2.3,
    post_insurance          = PR2.4,
    treatment               = PR15.1_baseline,
    baseline_prenatal_visit = PR11.1_baseline,
    first_time_parent       = PR2.5
  ) %>%
  dplyr::mutate(
    # Recode del outcome
    MP10.1_midpoint = dplyr::case_when(
      MP10.1_midpoint %in% c("Other > please describe",
                             "I have an upcoming appointment for my first prenatal care visit") ~ "Other",
      MP10.1_midpoint %in% c("Between 14 and 26 weeks", "27 weeks or later") ~
        "Between 14 and more than 27 weeks",
      TRUE ~ MP10.1_midpoint
    ),
    # Tratamiento como etiqueta
    treatment = dplyr::case_when(
      treatment == 1 ~ "Book Club",
      treatment == 2 ~ "Rosie",
      TRUE ~ NA_character_
    ),
    income            = as.factor(income),
    post_insurance_   = fct_lump_min(post_insurance, min = 10),
    pre_insurance_    = fct_lump_min(pre_insurance,  min = 10),
    MP10.1_midpoint   = fct_drop(as.factor(MP10.1_midpoint)) %>%
                          fct_relevel("Between 14 and more than 27 weeks"),
    baseline_prenatal_visit = fct_drop(as.factor(baseline_prenatal_visit)) %>%
                                fct_relevel(levels(.)[1])
  ) %>%
  dplyr::distinct()

# ---- Imputación simple para income (moda) ----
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

head(data)
dim(data)

# ---- Funciones auxiliares ----
# OR e IC95% para multinom() (Wald)
or_ci_multinom <- function(model, level = 0.95) {
  s   <- summary(model)
  bet <- coef(model)                     # matriz: filas = niveles outcome (ref excluida)
  se  <- s$standard.errors
  z   <- qnorm(1 - (1 - level)/2)

  lower <- bet - z * se
  upper <- bet + z * se

  out <- tibble::tibble(
    outcome_level = rep(rownames(bet), each = ncol(bet)),
    term          = rep(colnames(bet), times = nrow(bet)),
    estimate_OR   = as.numeric(exp(bet)),
    conf.low      = as.numeric(exp(lower)),
    conf.high     = as.numeric(exp(upper))
  )
  dplyr::arrange(out, outcome_level, term)
}

# ---- Descriptivos básicos ----
# (Rosie vs Book Club) vs MP10.1_midpoint
table(data$MP10.1_midpoint, data$treatment)
fisher.test(table(data$MP10.1_midpoint, data$treatment))

# ---- Modelos multinomiales (no estratificados) ----

# 1) treatment solo
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 2) treatment + age + race + education + income + post_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance_,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 3) treatment + post_insurance_ + pre_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + post_insurance_ + pre_insurance_,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 4) treatment + age + race + education + income + post_insurance_ + pre_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income +
    post_insurance_ + pre_insurance_,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 5) treatment + baseline_prenatal_visit
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + baseline_prenatal_visit,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 6) treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_prenatal_visit
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income +
    post_insurance_ + pre_insurance_ + baseline_prenatal_visit,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# ---- Estratificados / interacción con first_time_parent ----
# 1) treatment solo
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 2) treatment + age + race + education + income + post_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income + post_insurance_ +
    first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 3) treatment + post_insurance_ + pre_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + post_insurance_ + pre_insurance_ +
    first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 4) treatment + age + race + education + income + post_insurance_ + pre_insurance_
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income +
    post_insurance_ + pre_insurance_ +
    first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 5) treatment + baseline_prenatal_visit
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + baseline_prenatal_visit +
    first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)

# 6) treatment + age + race + education + income + post_insurance_ + pre_insurance_ + baseline_prenatal_visit
fit_rlm <- multinom(
  MP10.1_midpoint ~ treatment + age + race + education + income +
    post_insurance_ + pre_insurance_ + baseline_prenatal_visit +
    first_time_parent + treatment:first_time_parent,
  data = data, trace = FALSE
)
summary(fit_rlm)
or_ci_multinom(fit_rlm)
AIC(fit_rlm)
