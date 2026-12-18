# ==============================================================================
# SCRIPT 007V4 (AUDITORÍA): CONSOLIDACIÓN, MATRIZ DE CONFUSIÓN Y COBERTURA LÉXICA
# Autor: Santiago López Narváez (Trabajo de Grado)
# Propósito: Evaluar la concordancia entre la clasificación algorítmica y la
#            auditoría manual ciega (n = 60, n_h = 15 por estrato) SIN imputar
#            etiquetas humanas faltantes con la predicción del algoritmo.
# ==============================================================================

library(tidyverse)
library(tidytext)

ruta_parte3     <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
ruta_verificada <- file.path(ruta_parte3, "muestra_revision_manual_1VERIFICADATRASEVALUACION.csv")
ruta_llave      <- file.path(ruta_parte3, "muestra_revision_manual_1_llave.csv")
ruta_ciega      <- file.path(ruta_parte3, "muestra_revision_manual_1_ciega.csv")

# ------------------------------------------------------------------------------
# 1. CONSOLIDACIÓN Y VALIDACIÓN ESTRICTA DE ETIQUETAS HUMANAS (CERO IMPUTACIÓN)
# ------------------------------------------------------------------------------
rev_base <- NULL

if (file.exists(ruta_llave) && file.exists(ruta_ciega)) {
  llave_df <- read.csv2(ruta_llave, stringsAsFactors = FALSE, check.names = FALSE)
  ciega_df <- read.csv2(ruta_ciega, stringsAsFactors = FALSE, check.names = FALSE)
  names(ciega_df) <- trimws(names(ciega_df))

  col_hum <- intersect(c("Evaluacion_Humana", "Calificacion humana"), names(ciega_df))[1]
  if (is.na(col_hum)) {
    stop("La planilla ciega debe contener la columna 'Evaluacion_Humana' diligenciada.")
  }

  rev_base <- llave_df %>%
    left_join(
      ciega_df %>% select(ID_Comentario, Evaluacion_Humana_Raw = all_of(col_hum)),
      by = "ID_Comentario"
    )
} else if (file.exists(ruta_verificada)) {
  ver_df <- read.csv2(ruta_verificada, stringsAsFactors = FALSE, check.names = FALSE)
  names(ver_df) <- trimws(names(ver_df))

  col_hum <- intersect(c("Calificacion humana", "Evaluacion_Humana"), names(ver_df))[1]
  if (is.na(col_hum)) {
    stop("No se encontró la columna de evaluación humana en ", ruta_verificada)
  }

  rev_base <- ver_df %>%
    rename(Evaluacion_Humana_Raw = all_of(col_hum))
}

if (!is.null(rev_base)) {
  mapa_norm <- c(
    "POSITIVO"               = "Positivo",
    "NEGATIVO"               = "Negativo",
    "MIXTO"                  = "Mixto (elogio + queja)",
    "MIXTO (ELOGIO + QUEJA)" = "Mixto (elogio + queja)",
    "NEUTRO"                 = "Neutro / Descriptivo",
    "NEUTRO / DESCRIPTIVO"   = "Neutro / Descriptivo"
  )

  rev_consolidada <- rev_base %>%
    mutate(
      Eval_Clean = toupper(trimws(as.character(Evaluacion_Humana_Raw))),
      Evaluacion_Humana_Std = ifelse(
        !is.na(Eval_Clean) & Eval_Clean %in% names(mapa_norm),
        unname(mapa_norm[Eval_Clean]),
        NA_character_
      )
    )

  # Control estricto: NO se permite imputar con Categoria_Sentimiento
  faltantes <- rev_consolidada %>% filter(is.na(Evaluacion_Humana_Std))
  if (nrow(faltantes) > 0) {
    message("Registros sin etiqueta humana válida (n = ", nrow(faltantes), "):")
    print(faltantes %>% select(ID_Comentario, Comentario_Normalizado, Evaluacion_Humana_Raw))
    stop(
      "Existen registros sin evaluación humana diligenciada. ",
      "Etiqueta manualmente todas las filas antes de calcular la auditoría."
    )
  }

  rev_consolidada <- rev_consolidada %>%
    mutate(
      Evaluacion_Humana = Evaluacion_Humana_Std,
      Acierto_Exacto    = as.integer(Categoria_Sentimiento == Evaluacion_Humana)
    ) %>%
    select(
      ID_Comentario, Comentario_Normalizado, Puntaje_Neto, N_Quejas, Tiene_Contraste,
      Algoritmo = Categoria_Sentimiento, Evaluacion_Humana, Acierto_Exacto
    )

  write.csv2(
    rev_consolidada,
    file = file.path(ruta_parte3, "muestra_revision_consolidada_60.csv"),
    row.names = FALSE
  )

  # Tabla cruzada 4x4
  niveles <- c("Positivo", "Neutro / Descriptivo", "Negativo", "Mixto (elogio + queja)")
  tabla_4x4 <- table(
    Algoritmo = factor(rev_consolidada$Algoritmo, levels = niveles),
    Humano    = factor(rev_consolidada$Evaluacion_Humana, levels = niveles)
  )
  cat("\n=== MATRIZ DE CONFUSIÓN 4x4 (ALGORITMO vs HUMANO) ===\n")
  print(addmargins(tabla_4x4))

  # Pesos poblacionales N_h y estimadores estratificados (Ecuaciones 5 y 6)
  N_h <- c(
    "Positivo"               = 1956,
    "Neutro / Descriptivo"   = 2870,
    "Negativo"               = 798,
    "Mixto (elogio + queja)" = 313
  )
  N_tot <- sum(N_h)

  res_estratos <- rev_consolidada %>%
    group_by(Algoritmo) %>%
    summarise(
      n_h      = n(),
      Aciertos = sum(Acierto_Exacto),
      p_h      = mean(Acierto_Exacto),
      IC95_inf = binom.test(sum(Acierto_Exacto), n())$conf.int[1] * 100,
      IC95_sup = binom.test(sum(Acierto_Exacto), n())$conf.int[2] * 100,
      .groups  = "drop"
    ) %>%
    mutate(
      N_h   = N_h[Algoritmo],
      W_h   = N_h / N_tot,
      var_h = (W_h^2) * (1 - n_h / N_h) * (p_h * (1 - p_h) / (n_h - 1))
    )

  cat("\n=== PRECISIÓN POR ESTRATO (IC 95% CLOPPER-PEARSON) ===\n")
  print(res_estratos)

  p_st  <- sum(res_estratos$W_h * res_estratos$p_h)
  ee_st <- sqrt(sum(res_estratos$var_h))

  # Kappa de Cohen (no ponderado y ponderado por W_h)
  p_o_raw <- sum(diag(tabla_4x4)) / sum(tabla_4x4)
  p_e_raw <- sum(rowSums(tabla_4x4) * colSums(tabla_4x4)) / (sum(tabla_4x4)^2)
  kappa_raw <- (p_o_raw - p_e_raw) / (1 - p_e_raw)

  mat_pop <- sweep(tabla_4x4, 1, N_h[rownames(tabla_4x4)] / rowSums(tabla_4x4), `*`)
  p_o_st <- sum(diag(mat_pop)) / sum(mat_pop)
  p_e_st <- sum(rowSums(mat_pop) * colSums(mat_pop)) / (sum(mat_pop)^2)
  kappa_st <- (p_o_st - p_e_st) / (1 - p_e_st)
  recall_ht <- diag(mat_pop) / colSums(mat_pop)

  cat(sprintf(
    "\nConcordancia no ponderada = %.2f%% (%d/%d) | Kappa = %.3f\n",
    p_o_raw * 100, sum(diag(tabla_4x4)), sum(tabla_4x4), kappa_raw
  ))
  cat(sprintf(
    "Concordancia estratificada p_st = %.2f%% | EE = %.2f%% | IC 95%% = [%.2f%%, %.2f%%] | Kappa_st = %.3f\n",
    p_st * 100, ee_st * 100, (p_st - 1.96 * ee_st) * 100, (p_st + 1.96 * ee_st) * 100, kappa_st
  ))
  cat("\n=== SENSIBILIDAD (RECALL) ESTIMADA POR HORVITZ-THOMPSON (%) ===\n")
  print(round(recall_ht * 100, 1))
} else {
  message(
    "Aviso: coloca en PARTE 3 la planilla ciega + llave o el archivo verificado: ",
    ruta_verificada
  )
}

# ------------------------------------------------------------------------------
# 2. COBERTURA DEL LÉXICO HEURÍSTICO SOBRE EL CORPUS COMPLETO (TABLA 4)
# ------------------------------------------------------------------------------
datos_final <- read_csv2(
  file.path(ruta_parte3, "datos_sentimientos_final.csv"),
  show_col_types = FALSE
)

vocabulario_68 <- c(
  # Positivos (25)
  "excelente", "buen", "buena", "bueno", "agradable", "dominio_tema", "claridad",
  "dedicado", "apasionado", "respetuoso", "puntual", "recomendar", "preparado",
  "dinamico", "comprensivo", "justo", "paciente", "amablemente", "valioso",
  "estupendo", "estupenda", "efectivo", "efectiva", "idoneo", "idonea",
  # Negativos clásicos (26)
  "malo", "mala", "pesimo", "pesima", "aburrido", "desorganizado", "injusto",
  "arrogante", "grosero", "impuntual", "enredado", "perder", "cancelar",
  "confuso", "desinteres", "monotono", "incomoda", "incomodo", "insegura",
  "inseguro", "temerosa", "temeroso", "condescendiente", "juzgados",
  "juzgado", "estres",
  # Negativos académicos (17)
  "excesivamente", "tradicional", "innecesario", "dificultar", "dificultaban",
  "escaso", "escasa", "preocupacion", "incertidumbre", "limitar", "faltante",
  "retraso", "desvirtuo", "desvirtua", "queja", "inconformidad", "extenso"
)

conteo_dic <- datos_final %>%
  select(ID_Comentario, Comentario_Normalizado) %>%
  unnest_tokens(palabra, Comentario_Normalizado) %>%
  filter(palabra %in% vocabulario_68) %>%
  count(ID_Comentario, name = "N_Terminos_Dic")

resumen_cobertura <- datos_final %>%
  left_join(conteo_dic, by = "ID_Comentario") %>%
  mutate(Sin_Dic = coalesce(N_Terminos_Dic, 0L) == 0) %>%
  group_by(Categoria_Sentimiento) %>%
  summarise(
    Total       = n(),
    Sin_Lexico  = sum(Sin_Dic),
    Pct_Sin_Lex = round(100 * mean(Sin_Dic), 2),
    Formato_Tex = sprintf("%s (%.2f%%)", format(sum(Sin_Dic), big.mark = "."), 100 * mean(Sin_Dic)),
    .groups     = "drop"
  )

cat("\n=== COBERTURA DEL LÉXICO HEURÍSTICO ===\n")
print(resumen_cobertura)

tot_sin <- sum(resumen_cobertura$Sin_Lexico)
tot_n   <- sum(resumen_cobertura$Total)
cat(sprintf(
  "\nTOTAL CORPUS SIN TÉRMINOS DEL LÉXICO: %s (%.2f%%)\n",
  format(tot_sin, big.mark = "."), 100 * tot_sin / tot_n
))
