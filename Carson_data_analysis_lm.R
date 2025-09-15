library(readxl)
library(dplyr)
library(broom)
library(forcats)
library(gtsummary)
library(sandwich)
library(lmtest)
library(performance)

df_base <- read_excel("/Users/salazarda/Downloads/data.xlsx")
df_mp <- read_excel('/Users/salazarda/Downloads/Midpoint Dataset Clean- User Engagement. HM.xlsx')
df_compliance_rate <- read_excel('/Users/salazarda/Downloads/midpoint_well_baby_ratio.xlsx')
# head(df)

df_base <- df_base[-1, ]
df_mp <- df_mp[-1, ]

df_base <- df_base %>% mutate(ID = as.character(ID))
df_compliance_rate <- df_compliance_rate %>% mutate(ID = as.character(ID))
df_mp <- df_mp %>% mutate(ID = as.character(ID))


df <- df_base %>% 
  right_join(df_mp, by = "ID") %>% 
  right_join(df_compliance_rate, by='ID')

mapa_respuestas <- c(
  "Not at all" = 0,
  "Several days" = 1,
  "More than half the days" = 2,
  "Nearly every day" = 3
)

df_indice <- df %>%
  mutate(across(
    MP13.1_1:MP13.1_7,
    ~ mapa_respuestas[.],
    .names = "{.col}_num"
  )) %>%
  mutate(across(
    MP12.1_1:MP12.1_9,
    ~ mapa_respuestas[.],
    .names = "{.col}_depression"
  )) %>%
  rowwise() %>%
  mutate(
    total_ansiedad = sum(c_across(ends_with("_num")), na.rm = TRUE),
    indice_ansiedad = total_ansiedad / (ncol(across(ends_with("_num"))) * 3), 
    total_depression = sum(c_across(ends_with("_depression")), na.rm = TRUE),
    indice_depression = total_depression / (ncol(across(ends_with("_depression"))) * 3)
  ) %>%
  ungroup()



# ---- 1) preparar variables para el modelo ----
analysis_df <- df_indice %>%
  dplyr::select(compliance_rate_user, 
                PR1.2, # age
                PR1.3, # race/ethnicity
                PR1.4, # Education
                PR1.8, # Marital status
                PR1.10, # income
                PR2.2, # Parenting status <=6 mo
                PR2.3, # pre-insurance
                PR2.4, # post-insurance
                # PR12.1_2, # depression
                PR15.1, # Rosie vs Book Club
                PR11.1, # baseline prenatal visit?
                ID) %>%
  filter(!is.na(compliance_rate_user)) %>%
  mutate(
    PR1.2 = as.numeric(gsub("\\D", "", PR1.2)),
    
    PR1.3 = case_when(
      PR1.3 %in% c(
        'American Indian/Alaska Native,Latino/Hispanic', 
        'Asian,Latino/Hispanic', 'Asian,Native Hawaiian/Pacific Islander', 
        'Black/African American,American Indian/Alaska Native', 
        'Black/African American,American Indian/Alaska Native,Native Hawaiian/Pacific Islander', 
        'Black/African American,Asian', 
        'Black/African American,Latino/Hispanic', 
        'Black/African American,Native Hawaiian/Pacific Islander', 
        'White,American Indian/Alaska Native', 
        'White,Black/African American,American Indian/Alaska Native,Latino/Hispanic', 
        'White,Latino/Hispanic','White,Native Hawaiian/Pacific Islander', 
        'White,Black/African American', 'White,Asian'
      ) ~ "Multi-racial/Multi-etchnic",
      TRUE ~ PR1.3
    ),
    
    PR1.3  = fct_drop(as.factor(PR1.3)) %>% fct_relevel(levels(.)[1]),
    PR1.4  = fct_drop(as.factor(PR1.4)) %>% fct_relevel(levels(.)[1]),
    PR1.8  = fct_drop(as.factor(PR1.8)) %>% fct_relevel(levels(.)[1]),
    PR1.10 = fct_drop(as.factor(PR1.10)) %>% fct_relevel(levels(.)[1]),
    PR2.2  = fct_drop(as.factor(PR2.2)) %>% fct_relevel(levels(.)[1]),
    PR15.1 = fct_drop(as.factor(PR15.1)) %>% fct_relevel(levels(.)[1]), 
    PR2.3 = fct_drop(as.factor(PR2.3)) %>% fct_relevel(levels(.)[1]), 
    PR2.4 = fct_drop(as.factor(PR2.4)) %>% fct_relevel(levels(.)[1]), 
    PR11.1 = fct_drop(as.factor(PR11.1)) %>% fct_relevel(levels(.)[1])
  )


head(analysis_df)

# chequeo rápido
# sapply(analysis_df, class)
# summary(analysis_df$compliance_rate_user)

### conteos
data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, PR2.4, PR11.1, ID) %>% distinct()

### income
data %>% 
  dplyr::select(compliance_rate_user, PR1.10) %>% 
  group_by(PR1.10) %>%
  summarise(
    n = n(),
    mean_outcome = mean(compliance_rate_user, na.rm = TRUE)
  ) %>%
  mutate(freq = n / sum(n))

### raza
data %>% 
  dplyr::select(compliance_rate_user, PR1.3) %>% 
  group_by(PR1.3) %>%
  summarise(
    n = n(),
    mean_outcome = mean(compliance_rate_user, na.rm = TRUE)
  ) %>%
  mutate(freq = n / sum(n))

### edad
data %>%
  summarise(
    cor_outcome_edad = cor(compliance_rate_user, PR1.2, use = "complete.obs"),
    n = n()
  )

### education
data %>% 
  dplyr::select(compliance_rate_user, PR1.4) %>% 
  group_by(PR1.4) %>%
  summarise(
    n = n(),
    mean_outcome = mean(compliance_rate_user, na.rm = TRUE)
  ) %>% 
  mutate(freq = n / sum(n))

## insurance
data %>% 
  dplyr::select(compliance_rate_user, PR2.3) %>% 
  group_by(PR2.3) %>%
  summarise(
    n = n(),
    mean_outcome = mean(compliance_rate_user, na.rm = TRUE)
  ) %>% 
  mutate(freq = n / sum(n))


library(dplyr)
library(forcats)

# define cuáles son categóricas
cat_vars <- c("PR1.10", "PR1.3", "PR2.3", "PR1.4")

data <- data %>%
  mutate(
    across(all_of(cat_vars),
           ~ fct_lump_min(as.factor(.x),    # asegura factor
                          min = 10,           # umbral: <5 se va a "Otros"
                          other_level = "Other"))
  )


# PR1.2, # age
# PR1.3, # race/ethnicity
# PR1.4, # Education
# PR1.8, # Marital status
# PR1.10, # income
# PR2.2, # Parenting status <=6 mo
# PR2.3, # pre-insurance ~ post-insurance
# # PR12.1_2, # depression
# PR15.1, # Rosie vs Book Club


# Crude results
fit_lm <- lm(
  compliance_rate_user ~ PR15.1,
  data = data # analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, ID) %>% distinct()
)

check_model(fit_lm)

## para el crudo solo se debe comparar los grupos.

## 1) Normalidad (por grupo)
by(data$compliance_rate_user, data$PR15.1, shapiro.test)

## 2) Homogeneidad de varianzas
car::leveneTest(compliance_rate_user ~ PR15.1, data = data) 

## 3) t.test comparacion de muestras
t.test(compliance_rate_user ~ PR15.1, 
       data = data, 
       var.equal = TRUE)

## 4) estimacion de efecto d = (X_1 - X_2) / s_p
cohens_d(compliance_rate_user ~ PR15.1, 
        data = data, 
        pooled_sd = TRUE, 
        hedges.correction = TRUE)

## Regresiones lineales
fit_lm <- lm(
  compliance_rate_user ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10, 
  data = data# , na.action = na.exclude
  # data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, ID) %>% distinct()
)
summary(fit_lm)
confint(fit_lm)
check_model(fit_lm)

# Test con errores estándar robustos (HC3 es robusto común)
coeftest(fit_lm, vcov = vcovHC(fit_lm, type = "HC3"))
coefci(fit_lm, vcov = vcovHC(fit_lm, type = "HC3"))
summary(fit_lm)$adj.r.squared


fit_lm <- lm(
  compliance_rate_user ~ PR15.1 + PR2.3 + PR2.4, 
  data = data# , na.action = na.exclude
  # data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, ID) %>% distinct()
)
summary(fit_lm)
confint(fit_lm)
check_model(fit_lm)


fit_lm <- lm(
  compliance_rate_user ~ PR15.1 + PR11.1, 
  data = data# , na.action = na.exclude
  # data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, ID) %>% distinct()
)
summary(fit_lm)
confint(fit_lm)
check_model(fit_lm)


fit_lm <- lm(
  compliance_rate_user ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10 + PR2.3 + PR2.4 + PR11.1, 
  data = data# , na.action = na.exclude
  # data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, ID) %>% distinct()
)
summary(fit_lm)
confint(fit_lm)
check_model(fit_lm)




# Robusto: estandarizado por heterocedasticidad
# Test clásico (OLS)
coeftest(fit_lm)

# Test con errores estándar robustos (HC3 es robusto común)
coeftest(fit_lm, vcov = vcovHC(fit_lm, type = "HC3"))
coefci(fit_lm, vcov = vcovHC(fit_lm, type = "HC3"))
summary(fit_lm)$adj.r.squared



# library(MASS)
# 
# # Modelo inicial (sin transformar)
# fit_lm <- lm(
#   compliance_rate_user ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10,
#   data = analysis_df %>% dplyr::select(compliance_rate_user, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, ID) %>% distinct()
# )


# library(car)
# 
# # Estimar lambda para Yeo–Johnson
# pt <- powerTransform(fit_lm, family = "yjPower")
# pt  # te muestra λ estimado
# 
# # Aplicar la transformación manualmente (si quieres transformar y guardar)
# data$y_yj <- yjPower(data$compliance_rate_user, pt$lambda)
# 
# # Ajustar modelo ya transformado
# fit_yj <- lm(y_yj ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10,
#              data = data
# )
# summary(fit_yj)
# 
# check_model(fit_yj)



# 
# library(nnet)
# 
# fit_multinom <- multinom(
#   MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2,
#   data = analysis_df %>% filter(MP11.1 != 'NA', MP11.1 != 'PEND')
# )
# 
# tbl <- fit_multinom %>% tbl_regression(exponentiate = TRUE)

# (opcional) SE robustos:
# fit_lm_vcov <- sandwich::vcovHC(fit_lm, type = "HC3")

# ---- 3) presentar en gtsummary ----
tab_lm <- 
  tbl_regression(
    fit_lm,
    intercept = FALSE,
    # vcov = fit_lm_vcov,        # <- usa esto si activaste SE robustos
    estimate_fun = ~ style_sigfig(.x, digits = 3),
    pvalue_fun   = ~ style_pvalue(.x, digits = 3),
    # pattern = "{estimate} [{conf.low}, {conf.high}]",
    label = list(
      PR15.1 ~ "Treatment assigned",
      PR1.2  ~ "Age (years)",
      PR1.3  ~ "Race/Ethnicity",
      PR1.4  ~ "Highest education",
      PR1.8  ~ "Marital status",
      PR1.10 ~ "Household income (pre-tax)",
      PR2.2  ~ "Parenting an infant <6 mo"
    )
  ) %>%
  add_global_p() %>%          # p global para cada variable categórica
  add_n(location = "level") %>%
  add_glance_table(include = c(r.squared, adj.r.squared, AIC, BIC, sigma)) %>%
  bold_p(t = 0.05) %>%
  bold_labels() %>%
  italicize_levels()

tab_lm
