library(logistf)
library(readxl)
library(dplyr)
library(forcats)
library(gtsummary)
library(sandwich)

df_base <- read_excel("C:/Users/salazarda/Downloads/data.xlsx")
df_mp <- read_excel('C:/Users/salazarda/Downloads/Midpoint Dataset Clean- User Engagement. HM.xlsx')
# head(df)

df_base <- df_base[-1, ]
df_mp <- df_mp[-1, ]


df <- df_base %>%
  right_join(df_mp, by = "ID")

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
df_MP10.2_7 <- df_indice %>%
  dplyr::select(PR1.2, # How old are you?
                PR1.3, # What is your race/ethnicity? Select all that apply.
                PR1.4, # What is the highest level of education that you have completed?
                # PR1.5, # What is your sex?
                # PR1.6,  # What is your gender? - Selected Choice
                PR1.8, # What is your marital status?
                PR1.10, # What is your household income before taxes?
                PR2.2, # Are you parenting an infant who is 6 months old or younger?
                # SC5,
                # SC4,
                PR12.1_2, 
                # MP11.1, # During the past 6 months, how many times were you the patient at a hospital emergency room?
                PR15.1, # Which group were you assigned to?
                indice_ansiedad, 
                total_ansiedad, 
                total_depression, 
                indice_depression, 
                MP10.2_7
  ) %>% 
  mutate(PR1.2 = as.numeric(gsub("\\D", "", PR1.2)),
         # SC5 = as.numeric(SC5),
         # SC4 = as.numeric(SC4), 
         # MP11.1 = as.numeric(gsub("\\D", "", MP11.1)), 
         PR1.3 = case_when(PR1.3 %in% c('American Indian/Alaska Native,Latino/Hispanic', 
                                        'Asian,Latino/Hispanic', 'Asian,Native Hawaiian/Pacific Islander', 
                                        'Black/African American,American Indian/Alaska Native', 
                                        'Black/African American,American Indian/Alaska Native,Native Hawaiian/Pacific Islander', 
                                        'Black/African American,Asian', 
                                        'Black/African American,Latino/Hispanic', 
                                        'Black/African American,Native Hawaiian/Pacific Islander', 
                                        'White,American Indian/Alaska Native', 
                                        'White,Black/African American,American Indian/Alaska Native,Latino/Hispanic', 
                                        'White,Latino/Hispanic','White,Native Hawaiian/Pacific Islander', 
                                        'White,Black/African American', 'White,Asian') ~ "Multi-racial/Multi-etchnic",
                           TRUE ~ PR1.3)) %>% 
  filter(!(is.na(MP10.2_7) | MP10.2_7 == 'NA' | MP10.2_7 == '999')) %>% 
  transmute(
    total_ansiedad = as.numeric(total_ansiedad),
    indice_ansiedad = as.numeric(indice_ansiedad),
    total_depression = as.numeric(total_depression),
    indice_depression = as.numeric(indice_depression),
    # SC4 = as.numeric(SC4), # as.numeric(MP11.1),  # ajusta si ya es numérica
    # SC5 = as.numeric(SC5),
    # MP11.1 = as.numeric(MP11.1),
    PR1.2 = as.numeric(PR1.2),                     # edad (continua)
    PR1.3 = fct_drop(as.factor(PR1.3)),            # raza/etnia (categórica)
    PR1.4 = fct_drop(as.factor(PR1.4)),            # educación (categórica)
    PR1.8 = fct_drop(as.factor(PR1.8)),            # estado civil (categórica)
    PR1.10 = fct_drop(as.factor(PR1.10)),          # ingreso (categórica)
    PR2.2 = fct_drop(as.factor(PR2.2)),             # categórica
    PR15.1 = fct_drop(as.factor(PR15.1)),
    MP10.2_7 = as.factor(MP10.2_7)
  ) %>% 
  # (opcional) fija niveles de referencia explícitos
  mutate(
    PR1.3  = fct_relevel(PR1.3,  levels(PR1.3)[1]),
    PR1.4  = fct_relevel(PR1.4,  levels(PR1.4)[1]),
    PR1.8  = fct_relevel(PR1.8,  levels(PR1.8)[1]),
    PR1.10 = fct_relevel(PR1.10, levels(PR1.10)[1]),
    PR2.2  = fct_relevel(PR2.2,  levels(PR2.2)[1]), 
    PR15.1 =  fct_relevel(PR15.1,  levels(PR15.1)[1])
  )

model_firth <- logistf(MP10.2_7 ~ PR15.1 + PR1.2 + PR1.4 + PR1.8 + PR1.10 + PR2.2, data = df_MP10.2_7, 
                       control = logistf.control(maxit = 100, maxstep = 1),
                       plcontrol = logistpl.control(maxit = 500))


summary(model_firth)
check_model(model_firth)


# Multicolinealidad
car::vif(model_firth)

# Bondad de ajuste (pseudo-R2)
library(logistf)

# full
fit_full <- model_firth
LL_full  <- as.numeric(tail(fit_full$loglik, 1))  # última entrada

# null (solo intercepto)
fit_null <- logistf(MP10.2_7 ~ 1, data = df_MP10.2_7,
                    control = logistf.control(maxit=100, maxstep=1))
LL_null  <- as.numeric(tail(fit_null$loglik, 1))

R2_McF   <- 1 - (LL_full / LL_null)
R2_McF


phat <- predict(model_firth, type = "response")       # probabilidades
y    <- as.integer(df_MP10.2_7$MP10.2_7 == levels(df_MP10.2_7$MP10.2_7)[2])
R2_Tjur <- mean(phat[y==1]) - mean(phat[y==0])
R2_Tjur




library(dplyr)
library(forcats)
library(elrm)
library(coda)

# 1) Variables del modelo
vars <- c("PR15.1","PR1.2","PR1.3","PR1.4","PR1.8","PR1.10","PR2.2")
resp <- "MP10.2_7"

# 2) Filtra filas con NA en cualquiera de las variables del modelo
df_clean <- df_MP10.2_7 %>%
  dplyr::select(all_of(c(resp, vars))) %>%
  tidyr::drop_na()

# 3) (Opcional pero MUY útil) agrupa niveles raros en “Otros”
#    Ajusta min_n según tu tamaño; 5–10 suele ir bien.
df_clean <- df_clean %>%
  mutate(
    PR1.3  = fct_lump_min(PR1.3,  min = 10, other_level = "Other"),
    PR1.4  = fct_lump_min(PR1.4,  min = 10, other_level = "Other"),
    PR1.8  = fct_lump_min(PR1.8,  min = 10, other_level = "Other"),
    PR1.10 = fct_lump_min(PR1.10, min = 10, other_level = "Other")
  )

# 4) Colapsa por patrón covariable: r = éxitos, n = total
#    Asegúrate de que 'MP10.2_7' esté factor con niveles 0/1 (o similar)
pos_level <- levels(df_clean[[resp]])[2]  # asume binaria, toma el nivel "1"
dfc2 <- df_clean %>%
  group_by(across(all_of(vars))) %>%
  summarise(
    r = sum(.data[[resp]] == pos_level, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# 5) Chequeos previos
print(table(dfc2$r, dfc2$n))
stopifnot(!anyNA(dfc2))
stopifnot(all(dfc2$r <= dfc2$n))

# 6) Si SIGUE habiendo casi todo n=1 (muy disperso), elrm aporta poco.
#    Aun así, puedes correrlo. Define la fórmula r/n ~ predictores:
form <- as.formula(paste("r/n ~", paste(vars, collapse = " + ")))

fit_elrm <- elrm(
  formula  = form,
  interest = ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2,
  # r        = r,
  iter     = 200000,   # sube iter y burnIn para estabilidad
  burnIn   = 30000,
  dataset  = dfc2
)

summary(fit_elrm)

# 7) OR y CI
OR <- exp(coef(fit_elrm))
CI <- exp(confint(fit_elrm))
print(cbind(OR, CI))

# 8) Diagnósticos de cadena
mc <- as.mcmc(fit_elrm)
plot(mc)               # trazas y densidades
geweke.diag(mc)        # convergencia
