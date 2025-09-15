# ---- utils.R ----
extract_results <- function(model, term, outcome_level = NULL,
                            conf.level = 0.95, digits = 2) {
  zcrit <- qnorm(1 - (1 - conf.level) / 2)
  
  # Tipo de modelo y etiqueta de la medida
  measure <- if (inherits(model, "coxph")) {
    "HR"
  } else if (inherits(model, "glm")) {
    # asumo que la usas para Poisson (IRR)
    "IRR"
  } else if (inherits(model, "multinom") || inherits(model, "brmultinom")) {
    "RRR"
  } else {
    "exp(coef)"
  }
  
  aic_val <- suppressWarnings(tryCatch(AIC(model), error = function(e) NA_real_))
  
  # --- Extracción por tipo ---
  if (inherits(model, "multinom")) {
    if (is.null(outcome_level))
      stop("Para modelos multinomiales, especifica outcome_level (la categoría vs referencia).")
    
    summ <- summary(model)
    coefs <- summ$coefficients
    ses   <- summ$standard.errors
    
    if (!(outcome_level %in% rownames(coefs)))
      stop("'", outcome_level, "' no está entre las categorías: ",
           paste(rownames(coefs), collapse = ", "))
    
    if (!(term %in% colnames(coefs)))
      stop("Termino '", term, "' no encontrado. Disponible: ",
           paste(colnames(coefs), collapse = ", "))
    
    beta <- coefs[outcome_level, term]
    se   <- ses[outcome_level, term]
    
    est  <- exp(beta)
    ci   <- exp(c(beta - zcrit * se, beta + zcrit * se))
    z    <- beta / se
    pval <- 2 * pnorm(-abs(z))
    
  } else if (inherits(model, "brmultinom")) {
    if (is.null(outcome_level))
      stop("Para modelos brmultinom, especifica outcome_level.")
    
    b <- coef(model)
    V <- vcov(model)
    rn <- names(b)
    
    # Los nombres suelen ser "NivelOutcome:Termino"
    pat <- paste0("^", outcome_level, ":", term, "$")
    idx <- which(grepl(pat, rn))
    if (length(idx) == 0) {
      # Alternativa por si el orden viene invertido (menos común)
      pat2 <- paste0("^", term, ":", outcome_level, "$")
      idx  <- which(grepl(pat2, rn))
    }
    if (length(idx) == 0)
      stop("No se encontró el coeficiente para '", outcome_level, " × ", term,
           "'. Revisa names(coef(model)).")
    
    beta <- b[idx]
    se   <- sqrt(diag(V))[idx]
    
    est  <- exp(beta)
    ci   <- exp(c(beta - zcrit * se, beta + zcrit * se))
    z    <- beta / se
    pval <- 2 * pnorm(-abs(z))
    
  } else {
    # GLM Poisson o Cox (y genéricos con summary)
    b <- coef(model)
    if (is.null(b) || !(term %in% names(b))) {
      stop("No encontré el término '", term, "'. Revisa names(coef(model)).")
    }
    beta <- b[term]
    
    # SE y p-valor desde summary()
    sm   <- coef(summary(model))
    if (!(term %in% rownames(sm))) {
      stop("No encontré '", term, "' en summary().")
    }
    se_col <- grep("Std\\. Error|Std\\.Error|SE|se", colnames(sm), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(se_col)) stop("No pude identificar la columna de SE en summary(model).")
    se   <- sm[term, se_col]
    
    # p-value (columna suele llamarse Pr(>|z|) o similar)
    p_col <- grep("^Pr\\(", colnames(sm), value = TRUE)[1]
    pval  <- if (!is.na(p_col)) sm[term, p_col] else 2 * pnorm(-abs(beta / se))
    
    est  <- exp(beta)
    ci   <- tryCatch({
      exp(confint(model, parm = term, level = conf.level))
    }, error = function(e) {
      # Wald si confint no está disponible
      exp(c(beta - zcrit * se, beta + zcrit * se))
    })
  }
  
  # Salida e impresión
  out <- list(
    AIC = ifelse(is.na(aic_val), NA, round(aic_val, 2)),
    measure = measure,
    estimate = round(est, digits),
    CI_lower = round(ci[1], digits),
    CI_upper = round(ci[2], digits),
    p_value = signif(pval, 3),
    term = term,
    outcome_level = outcome_level
  )
  
  cat("AIC:", out$AIC, "\n")
  cat(measure, ":", out$estimate, "\n", sep = "")
  cat(sprintf("95%% CI: [%.2f, %.2f]\n", out$CI_lower, out$CI_upper))
  cat("p-value:", out$p_value, "\n")
  
  invisible(out)
}




# ---- report_interaction_effect ----
report_interaction_effect <- function(model,
                                      term = "treatmentRosie",
                                      moderator = "first_time_parent",
                                      outcome_level = NULL,
                                      conf.level = 0.95,
                                      digits = 2) {
  zcrit <- qnorm(1 - (1 - conf.level)/2)
  
  is_cox   <- inherits(model, "coxph")
  is_multi <- inherits(model, "multinom") || inherits(model, "brmultinom")
  
  measure <- if (is_cox) "HR" else if (is_multi) "RRR" else "exp(coef)"
  
  # --- Construir vector de coeficientes (b) y matriz V con nombres claros ---
  if (inherits(model, "brmultinom")) {
    b <- coef(model)                 # nombres: "Categoria:Termino"
    V <- vcov(model)
    all_names <- names(b)
  } else if (inherits(model, "multinom")) {
    # Para multinom construimos nombres estilo "Categoria:Termino"
    V <- vcov(model)
    C <- coef(model)                 # matriz (K-1 x p)
    rn <- rownames(C); cn <- colnames(C)
    b <- setNames(as.numeric(t(C)), as.vector(outer(rn, cn, paste, sep=":")))
    all_names <- names(b)
  } else {
    b <- coef(model)
    V <- vcov(model)
    all_names <- names(b)
  }
  
  if (is_multi && is.null(outcome_level))
    stop("En modelos multinomiales/brmultinom debes indicar outcome_level (categoría ≠ referencia).")
  
  # Prefijo para multinomial (coeficientes específicos por categoría)
  prefix <- if (is_multi) paste0("^", outcome_level, ":") else "^"
  
  # Helpers para encontrar nombres de coeficientes
  find_main <- function(term_name) {
    # main effect del tratamiento dentro (o no) del outcome
    pats <- c(paste0(prefix, term_name, "$"))
    hits <- unique(unlist(lapply(pats, grep, x = all_names, value = TRUE)))
    if (length(hits) != 1) stop("No se pudo identificar el término principal: ", term_name)
    hits
  }
  find_inter <- function(term_name, mod_level) {
    # interacción dentro del outcome (si aplica)
    if (is_multi) {
      pats <- c(
        paste0(prefix, term_name, ":", moderator, mod_level, "$"),
        paste0(prefix, moderator, mod_level, ":", term_name, "$")
      )
    } else {
      pats <- c(
        paste0("^", term_name, ":", moderator, mod_level, "$"),
        paste0("^", moderator, mod_level, ":", term_name, "$")
      )
    }
    hits <- unique(unlist(lapply(pats, grep, x = colnames(V), value = TRUE)))
    if (length(hits) == 0) return(NA_character_)
    hits[1]
  }
  
  # Detectar niveles del moderador presentes (a partir de nombres en V)
  detect_levels <- function() {
    # Buscar "moderator<algo>" en nombres que contengan también el term (interacción)
    if (is_multi) {
      patt <- paste0(prefix, "(?:", term, ":", moderator, "|", moderator, ".*:", term, ")")
    } else {
      patt <- paste0("^(?:", term, ":", moderator, "|", moderator, ".*:", term, ")")
    }
    inter_names <- grep(patt, colnames(V), value = TRUE)
    if (!length(inter_names)) return("1")  # fallback típico
    levs <- sub(".*" %>% paste0(moderator), "", inter_names)
    levs <- sub(":.*", "", levs)
    levs <- unique(levs[nchar(levs) > 0])
    if (!length(levs)) "1" else levs
  }
  
  mod_levels <- detect_levels()
  
  # Localizar término principal del tratamiento
  main_name <- find_main(term)
  
  # Función para estimar exp(L'b), SE y p de cualquier combinación lineal
  est_one <- function(L_idx, L_coef) {
    # L_idx: vector de nombres en b; L_coef: sus coeficientes (e.g., 1 para suma)
    idx <- match(L_idx, if (is_multi) colnames(V) else names(b))
    if (anyNA(idx)) {
      # Para multinom usamos colnames(V) como referencia; para cox/glm, names(b)
      stop("No se pudieron mapear índices para: ", paste(L_idx, collapse = ", "))
    }
    beta <- sum(b[L_idx] * L_coef)
    Var  <- as.numeric(t(L_coef) %*% V[idx, idx, drop = FALSE] %*% L_coef)
    se   <- sqrt(Var)
    z    <- beta / se
    c(estimate = exp(beta),
      lower    = exp(beta - zcrit * se),
      upper    = exp(beta + zcrit * se),
      p        = 2 * pnorm(-abs(z)))
  }
  
  # Armar resultados: referencia (sin interacción) + cada nivel del moderador
  out_list <- list()
  
  # Nivel de referencia del moderador (sin término de interacción)
  ref_lab <- tryCatch({
    xl <- model$xlevels[[moderator]]; if (is.null(xl)) "ref" else xl[1]
  }, error = function(e) "ref")
  
  ref_res <- est_one(L_idx = main_name, L_coef = 1)
  out_list[[length(out_list)+1]] <- data.frame(
    moderator_level = ref_lab,
    measure = measure,
    estimate = round(ref_res["estimate"], digits),
    CI_lower = round(ref_res["lower"], digits),
    CI_upper = round(ref_res["upper"], digits),
    p_value  = signif(ref_res["p"], 3),
    term = term,
    outcome_level = if (is_multi) outcome_level else NA_character_,
    AIC = suppressWarnings(tryCatch(round(AIC(model), 2), error = function(e) NA_real_)),
    row.names = NULL
  )
  
  # Niveles adicionales del moderador: sumar el término de interacción
  for (lev in mod_levels) {
    inter_name <- find_inter(term, lev)
    if (is.na(inter_name)) next  # si no existe ese nivel, se omite
    res <- est_one(L_idx = c(main_name, inter_name), L_coef = c(1, 1))
    out_list[[length(out_list)+1]] <- data.frame(
      moderator_level = lev,
      measure = measure,
      estimate = round(res["estimate"], digits),
      CI_lower = round(res["lower"], digits),
      CI_upper = round(res["upper"], digits),
      p_value  = signif(res["p"], 3),
      term = term,
      outcome_level = if (is_multi) outcome_level else NA_character_,
      AIC = suppressWarnings(tryCatch(round(AIC(model), 2), error = function(e) NA_real_)),
      row.names = NULL
    )
  }
  
  out <- do.call(rbind, out_list)
  
  # Impresión compacta
  if (is_multi) {
    cat("Categoría (outcome):", outcome_level, "\n")
  }
  cat("Efecto de", term, "por nivel de", moderator, "\n")
  for (i in seq_len(nrow(out))) {
    cat(sprintf("  %s = %s  ->  %s: %.2f, 95%% CI [%.2f, %.2f], p=%s\n",
                moderator, out$moderator_level[i], out$measure[i],
                out$estimate[i], out$CI_lower[i], out$CI_upper[i],
                format(out$p_value[i], digits = 3, scientific = TRUE)))
  }
  invisible(out)
}
