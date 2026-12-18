# ==============================================================================
# SCRIPT 008C: VALIDACIÓN MANUAL ESTRATIFICADA DEL MODELO TEMÁTICO LDA (K = 5)
# Autor: Santiago López Narváez (Trabajo de Grado)
# Propósito: Cumplir la evaluación empírica del Objetivo Específico 2 mediante
#            auditoría manual ciega por muestreo aleatorio estratificado
#            (n = 50; n_k = 10 por cada uno de los 5 tópicos claros).
# ==============================================================================

library(tidyverse)
library(readr)
library(writexl)
library(readxl)

RUTA_BASE   <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 4/LDA_RESULTADOS"
ARCHIVO_IN  <- file.path(RUTA_BASE, "08B_base_final_sentimiento_lda.csv")
ARCHIVO_CIEGO <- file.path(RUTA_BASE, "08C_muestra_ciega_validacion_topicos.xlsx")
ARCHIVO_LLAVE <- file.path(RUTA_BASE, "08C_llave_oculta_topicos.csv")

# ==============================================================================
# PARTE 1: EXTRAER MUESTRA ESTRATIFICADA CIEGA (n = 50; 10 POR TÓPICO)
# Ejecutar una sola vez para generar el Excel de etiquetado manual.
# ==============================================================================
generar_muestra_ciega <- function() {
  base <- read_csv2(ARCHIVO_IN, show_col_types = FALSE)

  topicos_validos <- c(
    "T1: Clase y Recursos",
    "T2: Contenidos y Aprendizaje",
    "T3: Evaluación y Notas",
    "T4: Práctica y Laboratorios",
    "T5: Didáctica y Trato"
  )

  base_clara <- base %>%
    filter(Etiqueta_Corta_Estricta %in% topicos_validos)

  set.seed(2026)
  muestra <- base_clara %>%
    group_by(Etiqueta_Corta_Estricta) %>%
    slice_sample(n = 10, replace = FALSE) %>%
    ungroup() %>%
    slice_sample(prop = 1) # Permutación aleatoria para evaluación ciega

  # Guardar llave oculta con la etiqueta del LDA
  write_excel_csv2(
    muestra %>% select(ID_Comentario, Topico_LDA = Etiqueta_Corta_Estricta, Prob_Max),
    ARCHIVO_LLAVE
  )

  # Exportar archivo ciego para revisión manual (sin columna del LDA)
  planilla_ciega <- muestra %>%
    transmute(
      ID_Comentario,
      Semestre,
      Tipo_Encuesta,
      Comentario = Comentario_Anonimizado,
      Topico_Humano = "" # Diligenciar con: T1, T2, T3, T4 o T5
    )

  rubrica <- tibble(
    Codigo = c("T1", "T2", "T3", "T4", "T5"),
    Nombre_Canonico = topicos_validos,
    Criterio = c(
      "Dinámica de clase, uso de diapositivas, ritmo/horas y resolución de ejercicios en sesión.",
      "Estructura conceptual, contenidos del curso, coherencia temática y aporte al aprendizaje.",
      "Parciales, criterios de calificación, entrega oportuna de notas, plazos y retroalimentación.",
      "Laboratorios, talleres aplicados, proyectos, equipos y pertinencia práctica profesional.",
      "Claridad explicativa, dinamismo pedagógico, disposición para resolver dudas y trato docente."
    )
  )

  write_xlsx(
    list("Muestra_Ciega_50" = planilla_ciega, "Rubrica_Topicos" = rubrica),
    path = ARCHIVO_CIEGO
  )

  message("Planilla ciega creada en: ", ARCHIVO_CIEGO)
  message("Diligencia la columna 'Topico_Humano' con T1, T2, T3, T4 o T5 y luego ejecuta evaluar_validacion_topicos().")
}

# ==============================================================================
# PARTE 2: EVALUAR CONCORDANCIA (MATRIZ 5x5, IC CLOPPER-PEARSON, MAE Y KAPPA)
# Ejecutar después de diligenciar la columna Topico_Humano en el Excel.
# ==============================================================================
evaluar_validacion_topicos <- function() {
  llave   <- read_csv2(ARCHIVO_LLAVE, show_col_types = FALSE)
  revisado <- read_excel(ARCHIVO_CIEGO, sheet = "Muestra_Ciega_50")

  mapa_cod <- c(
    "T1" = "T1: Clase y Recursos",
    "T2" = "T2: Contenidos y Aprendizaje",
    "T3" = "T3: Evaluación y Notas",
    "T4" = "T4: Práctica y Laboratorios",
    "T5" = "T5: Didáctica y Trato"
  )

  eval_df <- llave %>%
    left_join(revisado %>% select(ID_Comentario, Topico_Humano), by = "ID_Comentario") %>%
    mutate(
      Topico_Humano_Clean = str_to_upper(str_trim(as.character(Topico_Humano))),
      Topico_Humano_Full  = ifelse(Topico_Humano_Clean %in% names(mapa_cod),
                                   unname(mapa_cod[Topico_Humano_Clean]),
                                   str_trim(as.character(Topico_Humano))),
      Acierto = as.integer(Topico_LDA == Topico_Humano_Full)
    )

  if (any(is.na(eval_df$Topico_Humano_Full) | eval_df$Topico_Humano_Full == "")) {
    stop("Faltan filas por etiquetar en 'Topico_Humano'.")
  }

  niveles <- unname(mapa_cod)
  eval_df <- eval_df %>%
    mutate(
      Topico_LDA         = factor(Topico_LDA, levels = niveles),
      Topico_Humano_Full = factor(Topico_Humano_Full, levels = niveles)
    )

  # Matriz de confusión 5x5
  mat <- table(LDA = eval_df$Topico_LDA, Humano = eval_df$Topico_Humano_Full)
  cat("\n=== MATRIZ DE CONFUSIÓN 5x5 (LDA vs HUMANO) ===\n")
  print(mat)

  # Pesos poblacionales (n = 3,480 con tópico claro)
  N_h <- c(658, 527, 690, 778, 827)
  names(N_h) <- niveles
  N_tot <- sum(N_h)
  W_h <- N_h / N_tot

  # Precisión por tópico + IC 95% exacto Clopper-Pearson
  res_estrato <- eval_df %>%
    group_by(Topico_LDA) %>%
    summarise(
      n_h = n(),
      aciertos = sum(Acierto),
      p_h = mean(Acierto),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      IC_inf = binom.test(aciertos, n_h)$conf.int[1],
      IC_sup = binom.test(aciertos, n_h)$conf.int[2],
      N_h    = N_h[as.character(Topico_LDA)],
      W_h    = W_h[as.character(Topico_LDA)]
    ) %>%
    ungroup()

  cat("\n=== PRECISIÓN POR TÓPICO (IC 95% CLOPPER-PEARSON) ===\n")
  print(res_estrato %>% mutate(across(c(p_h, IC_inf, IC_sup), ~ round(.x * 100, 2))))

  # Estimador estratificado (Cochran / Eq. 5 y Eq. 6)
  p_st <- sum(res_estrato$W_h * res_estrato$p_h)
  var_st <- sum((res_estrato$W_h^2) * (1 - res_estrato$n_h / res_estrato$N_h) *
                  (res_estrato$p_h * (1 - res_estrato$p_h)) / (res_estrato$n_h - 1))
  ee_st <- sqrt(var_st)

  # Kappa de Cohen (no ponderado y ponderado por W_h)
  p_o_raw <- sum(diag(mat)) / sum(mat)
  p_e_raw <- sum(rowSums(mat) * colSums(mat)) / (sum(mat)^2)
  kappa_raw <- (p_o_raw - p_e_raw) / (1 - p_e_raw)

  mat_pop <- sweep(mat, 1, N_h / rowSums(mat), `*`)
  p_o_st <- sum(diag(mat_pop)) / sum(mat_pop)
  p_e_st <- sum(rowSums(mat_pop) * colSums(mat_pop)) / (sum(mat_pop)^2)
  kappa_st <- (p_o_st - p_e_st) / (1 - p_e_st)

  cat("\n=== RESUMEN GLOBAL VALIDACIÓN LDA ===\n")
  cat(sprintf("Concordancia muestral sin ponderar: %.2f%% (%d/%d)\n", p_o_raw * 100, sum(diag(mat)), sum(mat)))
  cat(sprintf("Concordancia estratificada (p_st) : %.2f%% (EE = %.2f%%, IC 95%%: [%.2f%%, %.2f%%])\n",
              p_st * 100, ee_st * 100, (p_st - 1.96 * ee_st) * 100, (p_st + 1.96 * ee_st) * 100))
  cat(sprintf("Kappa de Cohen sin ponderar       : %.3f\n", kappa_raw))
  cat(sprintf("Kappa de Cohen ponderado (W_h)    : %.3f\n", kappa_st))
}

# PASO 1: descomenta la siguiente línea para generar el Excel ciego:
# generar_muestra_ciega()

# PASO 2: después de diligenciar la columna Topico_Humano, descomenta esta línea:
# evaluar_validacion_topicos()
