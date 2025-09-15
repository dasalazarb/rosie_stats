library(readxl)
library(dplyr)
library(broom)
library(forcats)
library(gtsummary)
library(sandwich)
library(lmtest)
library(performance)
library(forcats)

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
  dplyr::select(SC8.y, 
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
  filter(!is.na(SC8.y)) %>%
  mutate(
    PR1.2 = as.numeric(gsub("\\D", "", PR1.2)),
    SC8.y = as.numeric(SC8.y),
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
data = analysis_df %>% dplyr::select(SC8.y, PR15.1, PR1.2, PR1.3, PR1.4, PR1.10, PR2.3, PR2.4, PR11.1, ID) %>% distinct()
# define cuáles son categóricas
cat_vars <- c("PR1.10", "PR1.3", "PR2.3", "PR1.4", "PR2.3", "PR2.4")

data <- data %>%
  mutate(
    across(all_of(cat_vars),
           ~ fct_lump_min(as.factor(.x),    # asegura factor
                          min = 10,           # umbral: <5 se va a "Otros"
                          other_level = "Other"))
  )


fit_p <- glm(SC8.y ~ PR15.1, family = poisson, data = data)
summary(fit_p)


phi <- sum(residuals(fit_p, type="pearson")^2) / df.residual(fit_p)
phi

library(AER)
dispersiontest(fit_p)

# Coeficientes con SE estándar
summary(fit_p)

# Intervalos de confianza en escala log
confint(fit_p)

# Intervalos en escala IRR
exp(confint(fit_p))

# IRR directamente
exp(coef(fit_p))



fit_p <- glm(SC8.y ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10 + PR2.4, family = poisson, data = data)
summary(fit_p)


phi <- sum(residuals(fit_p, type="pearson")^2) / df.residual(fit_p)
phi

library(AER)
dispersiontest(fit_p)

# Coeficientes con SE estándar
summary(fit_p)

# Intervalos de confianza en escala log
confint(fit_p)

# Intervalos en escala IRR
exp(confint(fit_p))

# IRR directamente
exp(coef(fit_p))


fit_p <- glm(SC8.y ~ PR15.1 + PR2.3 + PR2.4, family = poisson, data = data)
summary(fit_p)


phi <- sum(residuals(fit_p, type="pearson")^2) / df.residual(fit_p)
phi

library(AER)
dispersiontest(fit_p)

# Coeficientes con SE estándar
summary(fit_p)

# Intervalos de confianza en escala log
confint(fit_p)

# Intervalos en escala IRR
exp(confint(fit_p))

# IRR directamente
exp(coef(fit_p))




fit_p <- glm(SC8.y ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.10 + PR2.3 + PR2.4, family = poisson, data = data)
summary(fit_p)


phi <- sum(residuals(fit_p, type="pearson")^2) / df.residual(fit_p)
phi

library(AER)
dispersiontest(fit_p)

# Coeficientes con SE estándar
summary(fit_p)

# Intervalos de confianza en escala log
confint(fit_p)

# Intervalos en escala IRR
exp(confint(fit_p))

# IRR directamente
exp(coef(fit_p))

