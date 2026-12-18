# ==============================================================================
# SCRIPT 008A: CONSTRUCCIÓN DE DTM Y SELECCIÓN DE K PARA LDA (GIBBS)
# Entrada : PARTE 3/datos_sentimientos_final.csv
# Salidas : dtm_corpus_limpio.RData, candidatos_lda_k2_k10.RData,
#           08A_tabla_metricas_k.csv y 08A_metricas_seleccion_k.png
# ==============================================================================

library(tidyverse)
library(tidytext)
library(tm)
library(topicmodels)
library(Matrix)

# ------------------------------------------------------------------------------
# 1. RUTAS Y PARÁMETROS DEL MODELO
# ------------------------------------------------------------------------------
RUTA_PARTE3 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
RUTA_PARTE4 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 4"
RUTA_SALIDA <- file.path(RUTA_PARTE4, "LDA_RESULTADOS")
if (!dir.exists(RUTA_SALIDA)) dir.create(RUTA_SALIDA, recursive = TRUE)

ARCHIVO_IN <- file.path(RUTA_PARTE3, "datos_sentimientos_final.csv")
if (!file.exists(ARCHIVO_IN)) stop("No se encontró: ", ARCHIVO_IN)

MIN_TOKENS_DOC   <- 4     # Mínimo de lemas temáticos por comentario
MIN_DOCS_TERMINO <- 5     # Mínimo de comentarios por lema (poda cola Zipf)
MAX_PROP_DOCS    <- 0.50  # Excluye términos presentes en >50% del corpus

SEED        <- 1234
K_MIN       <- 2
K_MAX       <- 10
ALPHA_GIBBS <- 0.25       # Prior disperso (alpha < 1) acorde con textos cortos y Marco Teórico
DELTA_GIBBS <- 0.10       # Prior palabra-tópico estándar

CTRL_GIBBS <- list(
  seed   = SEED,
  burnin = 1000,
  iter   = 2000,
  keep   = 50,
  alpha  = ALPHA_GIBBS,
  delta  = DELTA_GIBBS
)

# ------------------------------------------------------------------------------
# 2. CARGA Y CONSTRUCCIÓN DE LA DTM (COHERENTE CON DEPURACIÓN DE 006V4)
# ------------------------------------------------------------------------------
datos_base <- read_csv2(ARCHIVO_IN, show_col_types = FALSE) %>%
  mutate(ID_Comentario = as.character(ID_Comentario)) %>%
  distinct(ID_Comentario, .keep_all = TRUE)

if ("Tipo_Comentario" %in% names(datos_base)) {
  datos_base <- datos_base %>% filter(Tipo_Comentario == "Comentario Útil")
}

stop_lda <- c(
  "docente", "profesor", "profesora", "maestro", "curso", "clase", "materia",
  "asignatura", "estudiante", "estudiantes", "semestre",
  "ser", "estar", "tener", "hacer", "haber", "poder", "deber", "dar", "ir",
  "querer", "parecer", "decir", "ver", "saber", "mismo", "cosa",
  "tambien", "siempre", "asi", "favor", "solo", "mas", "menos", "pues",
  "aunque", "adema", "ademas", "embargo", "gracia", "gracias", "gustar",
  "mucho", "muy", "serio", "bue", "bien", "buen", "bueno", "buena",
  "excelente", "mal", "malo", "mala", "agradable", "estupendo",
  "deberiar", "podrio", "estariar", "gustario", "teniar", "habiar",
  "parecio", "cumplio", "oportunidad_mejorar", "mejorar"
)

tokens <- datos_base %>%
  select(ID_Comentario, Texto_Procesado) %>%
  filter(!is.na(Texto_Procesado), Texto_Procesado != "") %>%
  unnest_tokens(palabra, Texto_Procesado) %>%
  mutate(
    palabra = chartr("áéíóúüñ", "aeiouun", palabra),
    palabra = recode(palabra, "diapositivo" = "diapositiva")
  ) %>%
  filter(
    str_length(palabra) >= 3,
    !str_detect(palabra, "^[0-9]+$"),
    !palabra %in% stop_lda
  )

n_docs_total <- n_distinct(tokens$ID_Comentario)

vocab <- tokens %>%
  distinct(ID_Comentario, palabra) %>%
  count(palabra, name = "n_docs") %>%
  filter(
    n_docs >= MIN_DOCS_TERMINO,
    n_docs <= MAX_PROP_DOCS * n_docs_total
  )

tokens_limpios <- tokens %>% semi_join(vocab, by = "palabra")

docs_ok <- tokens_limpios %>%
  count(ID_Comentario, name = "n_tok") %>%
  filter(n_tok >= MIN_TOKENS_DOC)

conteos <- tokens_limpios %>%
  semi_join(docs_ok, by = "ID_Comentario") %>%
  count(ID_Comentario, palabra)

dtm <- cast_dtm(conteos, document = ID_Comentario, term = palabra, value = n)

mat_bin <- cast_sparse(conteos, ID_Comentario, palabra, n)
mat_bin@x <- rep(1, length(mat_bin@x))

# Auditoría del sesgo de selección (incluidos vs. excluidos por longitud)
auditoria_seleccion <- datos_base %>%
  mutate(Estado_LDA = if_else(ID_Comentario %in% rownames(dtm), "Incluido en LDA", "Excluido (<4 lemas)")) %>%
  count(Estado_LDA, Categoria_Sentimiento, name = "n") %>%
  group_by(Estado_LDA) %>%
  mutate(Pct = round(100 * n / sum(n), 2)) %>%
  ungroup()

cat("\n================= VERIFICACIÓN DTM =================\n")
print(dtm)
cat("\nDistribución de sentimiento: Incluidos vs. Excluidos\n")
print(auditoria_seleccion, n = Inf)
write_excel_csv2(auditoria_seleccion, file.path(RUTA_SALIDA, "08A_auditoria_incluidos_excluidos.csv"))

save(dtm, mat_bin, conteos, docs_ok, vocab, stop_lda,
     MIN_TOKENS_DOC, MIN_DOCS_TERMINO, MAX_PROP_DOCS,
     file = file.path(RUTA_SALIDA, "dtm_corpus_limpio.RData"))

# ------------------------------------------------------------------------------
# 3. MÉTRICAS DE EVALUACIÓN PARA K = 2..10
# ------------------------------------------------------------------------------
calc_umass <- function(modelo, bin, n_top = 10) {
  phi      <- posterior(modelo)$terms
  terminos <- colnames(phi)
  coh      <- numeric(nrow(phi))
  for (t in seq_len(nrow(phi))) {
    top <- terminos[order(phi[t, ], decreasing = TRUE)[seq_len(n_top)]]
    idx <- match(top, colnames(bin))
    sub <- bin[, idx, drop = FALSE]
    co  <- as.matrix(Matrix::crossprod(sub))
    dfr <- diag(co)
    s   <- 0
    for (i in 2:n_top) {
      for (j in 1:(i - 1)) s <- s + log((co[i, j] + 1) / dfr[j])
    }
    coh[t] <- s
  }
  mean(coh)
}

calc_caojuan <- function(phi) {
  normas   <- sqrt(rowSums(phi^2))
  phi_norm <- phi / normas
  sim_mat  <- tcrossprod(phi_norm)
  mean(sim_mat[upper.tri(sim_mat)])
}

calc_deveaud <- function(phi) {
  k <- nrow(phi); eps <- 1e-12; divs <- c()
  for (i in 1:(k - 1)) {
    for (j in (i + 1):k) {
      p <- phi[i, ] + eps; p <- p / sum(p)
      q <- phi[j, ] + eps; q <- q / sum(q)
      m <- 0.5 * (p + q)
      divs <- c(divs, 0.5 * sum(p * log(p / m)) + 0.5 * sum(q * log(q / m)))
    }
  }
  mean(divs)
}

message("Ajustando modelos LDA Gibbs (alpha = ", ALPHA_GIBBS, ") para K = ", K_MIN, " a ", K_MAX, "...")

resultados_k <- map_dfr(K_MIN:K_MAX, function(k) {
  message("  -> K = ", k)
  m   <- LDA(dtm, k = k, method = "Gibbs", control = CTRL_GIBBS)
  phi <- posterior(m)$terms
  gam <- posterior(m)$topics
  tibble(
    K                 = k,
    LogLik            = as.numeric(logLik(m)),
    CaoJuan2009       = calc_caojuan(phi),
    Deveaud2014       = calc_deveaud(phi),
    Coherencia_UMass  = calc_umass(m, mat_bin, n_top = 10),
    Mediana_Gamma_Max = median(apply(gam, 1, max)),
    modelo            = list(m)
  )
})

tabla_metricas_k <- resultados_k %>% select(-modelo)
write_excel_csv2(tabla_metricas_k, file.path(RUTA_SALIDA, "08A_tabla_metricas_k.csv"))

# Gráfico en 4 paneles con escalas originales (evita el Score_Global arbitrario)
df_plot_k <- tabla_metricas_k %>%
  select(K, LogLik, CaoJuan2009, Deveaud2014, Coherencia_UMass) %>%
  pivot_longer(-K, names_to = "Metrica", values_to = "Valor") %>%
  mutate(
    Metrica = factor(
      Metrica,
      levels = c("LogLik", "CaoJuan2009", "Deveaud2014", "Coherencia_UMass"),
      labels = c(
        "Log-verosimilitud (maximizar)",
        "CaoJuan 2009 - Similitud coseno (minimizar)",
        "Deveaud 2014 - Divergencia J-S (maximizar)",
        "Coherencia UMass (cercano a 0 = mejor)"
      )
    )
  )

plot_metricas_4p <- ggplot(df_plot_k, aes(x = K, y = Valor)) +
  geom_line(color = "#1F4E79", linewidth = 0.95) +
  geom_point(size = 2.6, color = "#C0392B") +
  facet_wrap(~ Metrica, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = K_MIN:K_MAX) +
  labs(
    title    = "Métricas diagnósticas para la selección del número de tópicos (K = 2 a 10)",
    subtitle = paste0("LDA Gibbs (alpha = ", ALPHA_GIBBS, ", delta = ", DELTA_GIBBS, ", iter = 2000) — escalas originales"),
    x        = "Número de tópicos (K)",
    y        = "Valor de la métrica"
  ) +
  theme_minimal(base_size = 11.5)

ggsave(
  file.path(RUTA_SALIDA, "08A_metricas_seleccion_k.png"),
  plot_metricas_4p, width = 11, height = 6.8, dpi = 300, bg = "white"
)

save(resultados_k, tabla_metricas_k, K_MIN, K_MAX, ALPHA_GIBBS, DELTA_GIBBS,
     file = file.path(RUTA_SALIDA, "candidatos_lda_k2_k10.RData"))

print(tabla_metricas_k, n = Inf)
message("✅ SCRIPT 008A COMPLETADO. Revisa las métricas y los términos de K=3, 4 y 5 antes de correr 008B.")