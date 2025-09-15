# Load the packages
library(readxl)
library(dplyr)
library(forcats)
library(gtsummary)
library(gt)
library(writexl)
library(dplyr)

df <- read_excel("C:/Users/salazarda/Downloads/data.xlsx")
head(df)

df <- df[-1, ]
head(df)

df_temp <- df %>% 
  dplyr::select(PR2.2, # Are you parenting an infant who is 6 months old or younger?
                PR1.3, # What is your race/ethnicity? Select all that apply.
                PR1.7, # Which of the following best describes your sexual orientation? - Selected Choice
                PR1.6, # What is your gender? - Selected Choice
                PR1.4, # What is the highest level of education that you have completed?
                PR1.8, # What is your marital status?
                PR1.10, # What is your household income before taxes?
                PR15.1, # Which group were you assigned to?
                PR1.2 # How old are you?
                ) %>% 
  mutate(PR1.2 = as.numeric(gsub("\\D", "", PR1.2)), 
         PR1.7 = case_when(PR1.7 == 'Other, please describe:' ~ "Other", TRUE ~ PR1.7),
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
                           TRUE ~ PR1.3), 
         PR2.2 = fct_relevel(
           PR2.2, 
           "Yes", 
           "No"
         ),
         PR1.10 = fct_relevel(
           PR1.10,
           "0-30K",
           "30K-50K",
           "50K-75K",
           "75K-100K",
           "100K-200K",
           "200K>"
         ), 
         PR1.4 = fct_relevel(
           PR1.4,
           "Less than high school",
           "High school graduate or GED",
           "Associate’s Degree",
           "Bachelor’s Degree",
           "Master’s Degree",
           "Doctoral or Professional Degree"
         ), 
         PR1.3 = fct_relevel(
           PR1.3,
           "Black/African American",
           "Asian",
           "Latino/Hispanic",
           "Multi-racial/Multi-etchnic",
           "American Indian/Alaska Native"
         ),
         PR1.7 = fct_relevel(
           PR1.7,
           "Straight or heterosexual",
           "Bisexual",
           "Lesbian, gay, or homosexual",
           "Prefer not to say",
           "Other"
         ), 
         PR1.6 = fct_relevel(
           PR1.6, 
           'Woman', 
           'Non-binary or genderqueer'
         ), 
         PR1.8 = fct_relevel(
           PR1.8, 
           "Married", 
           "Not married, but living with a partner", 
           "Never married", 
           "Divorced", 
           "Separated"
         )
  )


# primero obtienes los Ns por grupo
n_overall <- nrow(df_temp)
n_by_group <- df_temp %>%
  dplyr::count(PR15.1) %>%
  dplyr::pull(n)

# si tus grupos están en orden específico
group_names <- levels(as.factor(df_temp$PR15.1)) # o c("Book Club", "PEND", "Rosie")

# creas las etiquetas "Nombre (n=...)"
group_labels <- paste0(group_names, " \n (n=", n_by_group, ")")

# tema compacto
theme_gtsummary_compact()

# ---- tabla gtsummary estratificada por Group ----

tabla <- df_temp %>% 
tbl_summary(
  by = PR15.1, 
  type = list(
    PR1.2 ~ "continuous2",
    c(PR1.3, PR1.4, PR1.8, PR1.10, PR2.2) ~ "categorical"
  ),
  statistic = list(
    all_continuous()  ~ c("{mean} ({sd})"),
    all_categorical() ~ "{n} ({p})"
  ),
  label = list(
    PR2.2   ~ "Parenting status",
    PR1.2   ~ "Age (years)",
    PR1.3   ~ "Race/Ethnicity",
    PR1.4   ~ "Highest education",
    PR1.8   ~ "Marital status",
    PR1.10  ~ "Household income",
    PR1.7 ~ "Sexual Orientation", 
    PR1.6 ~ "Gender Identity"
  ),
  # missing = "no"   # no muestra fila de Missing
) %>%
add_overall() %>%                                   # columna "Overall"
# add_n() %>%                                         # N por fila
add_p(test = list(
  all_continuous()  ~ "kruskal.test"#,               # continuo: no paramétrico
  # all_categorical() ~ "chisq.test"                  # categórico: chi-cuadrado
)) %>%
add_q() %>%                                         # FDR q-values (opcional)
bold_labels() %>% 
  modify_header(
    stat_0 ~ paste0("**Overall (N=", n_overall, ")**"),
    stat_1 ~ paste0("**", group_labels[1], "**"),
    stat_2 ~ paste0("**", group_labels[2], "**"),
    # stat_3 ~ paste0("**", group_labels[3], "**")
  ) %>% 
  modify_spanning_header(
    c(stat_1, stat_2) ~ "**Treatment Received**"
  ) %>%
  modify_header(label ~ "")

tabla_df <- as_tibble(tabla, col_labels = TRUE)  # col_labels = TRUE para mantener nombres

# Exportar a Excel
write_xlsx(tabla_df, "C:/Users/salazarda/Downloads/tabla_resultados.xlsx")
