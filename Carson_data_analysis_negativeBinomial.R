library(MASS)
library(DHARMa)
library(pscl)
library(performance)
library(car)
library(visreg)

## Assumptions:

# 1. La variable es de conteo (no negativa)
summary(analysis_df$MP11.1)
any(analysis_df$MP11.1 < 0)   # debe ser FALSE
hist(analysis_df$MP11.1, breaks = 30)


# 2) ¿Hay sobredispersión? (Poisson como referencia)
m_pois <- glm(MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2, data = analysis_df, family = poisson)

# Dispersión: razón Var/Media aproximada vía residuales
dispersion <- sum(residuals(m_pois, type = "pearson")^2) / m_pois$df.residual
dispersion  # > 1.2–1.5 sugiere sobredispersión

# Alternativa con performance:
check_overdispersion(m_pois)  # reporta ratio y p-valor


# 3) Ajusta NB y verifica que la sobredispersión se captura
m_nb <- glm.nb(MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2,
               data = analysis_df)
summary(m_nb)     # mira el parámetro de dispersión (theta)

# Comparación con Poisson (AIC y test de verosimilitudes)
AIC(m_pois, m_nb)
anova(m_pois, m_nb, test = "LRT")  # si NB mejora significativamente -> justifica NB


# 4) Linealidad en el enlace log (especificación del predictor)
# Visualiza relaciones condicionales (escala del predictor lineal)
visreg(m_nb)  # mira si hay curvaturas

# Probar splines naturales para una covariable continua (ejemplo genérico):
# install.packages("splines"); library(splines)
# m_nb_s <- glm.nb(y ~ ns(x_cont, df=3) + otras, data=..., link=log)
# compara AIC:
# AIC(m_nb, m_nb_s)

  # 1. Verificar si un predictor continuo necesita splines
library(splines)
m_nb_spline <- glm.nb(MP11.1 ~ ns(PR1.2, df = 3) + PR15.1 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2, data = analysis_df)
AIC(m_nb, m_nb_spline)   # si spline mejora significativamente → relación no lineal

  # 2. Diagnóstico con residuales simulados
library(DHARMa)
sim_nb <- simulateResiduals(m_nb, n = 1000)
plot(sim_nb)             # uniformidad, dispersión, outliers
testDispersion(sim_nb)
testZeroInflation(sim_nb)


# 5) Independencia de las observaciones
# Diagnóstico general con DHARMa (residuales simulados, robustos):
sim_nb <- simulateResiduals(m_nb, n = 1000)
plot(sim_nb)            # uniformidad, outliers, patrones
testDispersion(sim_nb)  # sobredispersión residual


# 6) Ceros excesivos (zero inflation)
# Prueba específica en DHARMa:
testZeroInflation(sim_nb)

# Comparar NB estándar vs. Zero-Inflated NB
m_zinb <- zeroinfl(MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2,
                   data = analysis_df, dist = "negbin")
AIC(m_nb, m_zinb)


check_model(m_nb)                 # suite de gráficos/chequeos (performance)
r2(m_nb)                          # pseudo-R2 (Nagelkerke, etc.)


## MODEL
#Poisson model
library(AER)
model_pois <- glm(MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2, data = analysis_df, family = poisson)
dispersiontest(model_pois)

#Negative Binomial model
library(MASS)
model_nb <- glm.nb(MP11.1 ~ PR15.1 + PR1.2 + PR1.3 + PR1.4 + PR1.8 + PR1.10 + PR2.2,
                   data = analysis_df)
summary(model_nb)
check_model(model_nb)
testDispersion(model_nb)
testZeroInflation(model_nb)

# Razones de tasas (IRR) e IC95%
exp(coef(model_nb))
exp(confint(model_nb))

# Esta variable es un conteo discreto (veo que tiene los valores '0', '1', '2', '3 o mas'). Hay una pregunta adicional (MP11.1_Text) que dice: "si 3 o mas, cuantas veces?", las madres respondieron NA, 3 o varias.
# Por lo que tome como 3 como valor minimo para "3 o mas". Para Esta variable no podemos usar regresion lineal dado que viola supuestos de homocedasticidad. La recomendacion seria una regresión binomial negativa. 

table(analysis_df$MP11.1)

mean(analysis_df$MP11.1 == 0)   # proporción de ceros observados

# Poisson
model_pois <- glm(MP11.1 ~ 1, data=analysis_df, family=poisson)
pred_pois <- mean(rpois(100000, lambda = exp(coef(model_pois))) == 0)

# NB
library(MASS)
model_nb <- glm.nb(MP11.1 ~ 1, data=analysis_df)
pred_nb <- mean(rnbinom(100000, mu = exp(coef(model_nb)), size = model_nb$theta) == 0)

c(obs = mean(analysis_df$MP11.1 == 0),
  pois = pred_pois,
  nb = pred_nb)

# Aunque el outcome presenta un alto porcentaje de ceros (76%), el modelo binomial negativo capturó adecuadamente esta proporción (predicción de 75.9%), 
# sugiriendo que no hay inflación de ceros más allá de lo esperado por la variabilidad de la distribución. 
# Por lo tanto, se utilizó regresión binomial negativa en lugar de modelos de inflación de ceros.

# sum(is.na(analysis_df$MP11.1))
# 
# library(MASS)
# 
# # Modelo crudo (solo exposición principal)
# model_nb_crudo <- glm.nb(MP11.1 ~ PR15.1, data = analysis_df)
# 
# summary(model_nb_crudo)
# 
# # Razones de tasas (IRR) e IC95%
# exp(coef(model_nb_crudo))
# exp(confint(model_nb_crudo))
# 
# 
# # I obtained the following regression with covariates results: Estimate = 0.08733, Std. Error = 0.20327, p-value = 0.667458.
# # The crude regression gave: Estimate = 0.02073, p-value = 0.923.
# # There is no difference in terms of Rosie group for ER visits (mom).

### checking the labels anb data

# df %>% 
#   dplyr::filter(!((is.na(MP10.2_7) | MP10.2_7 == "NA") | MP10.2_7 == '999')) %>% 
#   dplyr::select(MP10.2_7, PR15.1) %>%
#   count(MP10.2_7, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   )
# 
# 
# df %>% 
#   dplyr::filter(!((is.na(MP8.1) | MP8.1 == "NA") | MP8.1 == '999')) %>% 
#   dplyr::select(MP8.1, PR15.1) %>%
#   count(MP8.1, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   )
# 
# df %>% 
#   dplyr::filter(!((is.na(SC4.x) | SC4.x == "NA") | SC4.x == '999')) %>% 
#   dplyr::select(SC4.x, PR15.1) %>%
#   count(SC4.x, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   ) %>% print(n=200)
# 
# df %>% 
#   dplyr::filter(!((is.na(MP11.1) | MP11.1 == "NA") | MP11.1 == '999')) %>% 
#   dplyr::select(MP11.1, PR15.1) %>%
#   count(MP11.1, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   ) %>% print(n=200)
# 
# df %>% 
#   dplyr::filter(!((is.na(SC7.y) | SC7.y == "NA") | SC7.y == '999')) %>%
#   dplyr::select(SC7.y, PR15.1) %>%
#   count(SC7.y, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   ) %>% print(n=200)
# 
# df %>% 
#   dplyr::filter(!((is.na(MP8.2) | MP8.2 == "NA") | MP8.2 == '999')) %>%
#   dplyr::select(MP8.2, PR15.1) %>%
#   count(MP8.2, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   ) %>% print(n=200)
# 
# df %>% 
#   dplyr::filter(!((is.na(...277) | ...277 == "NA") | ...277 == 'NA1')) %>%
#   dplyr::select(...277, PR15.1) %>%
#   count(...277, PR15.1) %>%
#   tidyr::pivot_wider(
#     names_from = PR15.1,
#     values_from = n,
#     values_fill = 0
#   ) %>% print(n=200)
