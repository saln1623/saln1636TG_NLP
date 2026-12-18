# ==============================================================================
# SCRIPT 008B: MODELO LDA FINAL, DIAGNÓSTICO GAMMA, CRUCES Y MAPEO DACA
# Entrada : candidatos_lda_k2_k10.RData + PARTE 3/datos_sentimientos_final.csv
# ==============================================================================

library(tidyverse)
library(tidytext)
library(topicmodels)
library(ggrepel)

RUTA_PARTE3 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
RUTA_PARTE4 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 4"
RUTA_SALIDA <- file.path(RUTA_PARTE4, "LDA_RESULTADOS")
if (!dir.exists(RUTA_SALIDA)) dir.create(RUTA_SALIDA, recursive = TRUE)

load(file.path(RUTA_SALIDA, "candidatos_lda_k2_k10.RData"))
if (!exists("ALPHA_GIBBS")) ALPHA_GIBBS <- 0.25

# >>> ELIGE AQUÍ 4 o 5 (todo lo demás se ajusta automáticamente) <<<
K_FINAL      <- 5
UMBRAL_GAMMA <- 0.40   # Umbral mínimo de asignación clara (azar: 0.25 en K=4, 0.20 en K=5)

modelo_final <- resultados_k$modelo[[which(resultados_k$K == K_FINAL)]]
phi          <- posterior(modelo_final)$terms
gamma        <- posterior(modelo_final)$topics

# ------------------------------------------------------------------------------
# 1. TÉRMINOS BETA Y ETIQUETAS CORREGIDAS AL ORDEN REAL
# ------------------------------------------------------------------------------
top_terminos <- tidy(modelo_final, matrix = "beta") %>%
  group_by(topic) %>%
  slice_max(beta, n = 12, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(topic, desc(beta))

if (K_FINAL == 4) {
  ETIQUETAS_TOPICOS <- c(
    "T1: Enseñanza, Contenidos y Proceso de Aprendizaje",
    "T2: Aplicación Práctica, Proyectos y Laboratorios",
    "T3: Evaluación, Tiempos y Carga Académica",
    "T4: Claridad Explicativa, Dinamismo y Trato Docente"
  )
  ETIQUETAS_CORTAS <- c(
    "T1: Contenidos y Aprendizaje",
    "T2: Práctica y Laboratorios",
    "T3: Evaluación y Carga",
    "T4: Didáctica y Trato"
  )
  DIMENSIONES_DACA <- c(
    "Dominio y Enseñanza (Contenidos)",
    "Dominio (Aplicación Práctica)",
    "Enseñanza (Evaluación y Gestión)",
    "Enseñanza y Relaciones Interpersonales"
  )
} else if (K_FINAL == 5) {
  ETIQUETAS_TOPICOS <- c(
    "T1: Desarrollo de Clase, Diapositivas y Ejercicios",
    "T2: Contenidos, Conceptos y Proceso de Aprendizaje",
    "T3: Evaluación, Entrega de Notas y Retroalimentación",
    "T4: Aplicación Práctica, Proyectos y Laboratorios",
    "T5: Claridad Explicativa, Dinamismo y Trato Docente"
  )
  ETIQUETAS_CORTAS <- c(
    "T1: Clase y Recursos",
    "T2: Contenidos y Aprendizaje",
    "T3: Evaluación y Notas",
    "T4: Práctica y Laboratorios",
    "T5: Didáctica y Trato"
  )
  DIMENSIONES_DACA <- c(
    "Enseñanza (Recursos y Dinámica)",
    "Dominio y Enseñanza (Contenidos)",
    "Enseñanza (Evaluación y Gestión)",
    "Dominio (Aplicación Práctica)",
    "Enseñanza y Relaciones Interpersonales"
  )
} else {
  stop("Define etiquetas para K_FINAL = ", K_FINAL)
}

mapa_topicos <- tibble(
  Topico          = seq_len(K_FINAL),
  Etiqueta_Topico = factor(ETIQUETAS_TOPICOS, levels = ETIQUETAS_TOPICOS),
  Etiqueta_Corta  = factor(ETIQUETAS_CORTAS,  levels = ETIQUETAS_CORTAS),
  Dimension_DACA  = DIMENSIONES_DACA
)

paleta <- RColorBrewer::brewer.pal(max(3, K_FINAL), "Dark2")[seq_len(K_FINAL)]

# ------------------------------------------------------------------------------
# 2. DIAGNÓSTICO DE PROBABILIDAD MÁXIMA (GAMMA) Y "SIN TÓPICO CLARO"
# ------------------------------------------------------------------------------
gamma_df <- as_tibble(gamma, rownames = "ID_Comentario")
colnames(gamma_df)[-1] <- paste0("Gamma_T", seq_len(K_FINAL))

asignacion <- gamma_df %>%
  mutate(
    Topico_Raw      = max.col(gamma, ties.method = "first"),
    Prob_Max        = apply(gamma, 1, max),
    Topico_Estricto = if_else(Prob_Max >= UMBRAL_GAMMA, Topico_Raw, NA_integer_)
  )

cat("\n=== DISTRIBUCIÓN DE Prob_Max (K =", K_FINAL, ") ===\n")
print(summary(asignacion$Prob_Max))
print(round(quantile(asignacion$Prob_Max, probs = c(0.10, 0.25, 0.50, 0.75, 0.90)), 3))
cat(sprintf(
  "Comentarios con Prob_Max < %.2f (Sin tópico claro): %d de %d (%.1f%%)\n",
  UMBRAL_GAMMA,
  sum(asignacion$Prob_Max < UMBRAL_GAMMA),
  nrow(asignacion),
  100 * mean(asignacion$Prob_Max < UMBRAL_GAMMA)
))

plot_hist_gamma <- ggplot(asignacion, aes(x = Prob_Max)) +
  geom_histogram(bins = 30, fill = "#2E6B9E", color = "white", alpha = 0.85) +
  geom_vline(xintercept = 1 / K_FINAL, linetype = "dashed", color = "#C62828", linewidth = 0.9) +
  geom_vline(xintercept = UMBRAL_GAMMA, linetype = "dotted", color = "#EF6C00", linewidth = 1.0) +
  ggplot2::annotate("text", x = 1 / K_FINAL + 0.01, y = Inf, vjust = 2.0, hjust = 0,
                    label = paste0("Azar (", round(1 / K_FINAL, 2), ")"),
                    color = "#C62828", fontface = "bold", size = 3.5) +
  ggplot2::annotate("text", x = UMBRAL_GAMMA + 0.01, y = Inf, vjust = 3.8, hjust = 0,
                    label = paste0("Umbral (", UMBRAL_GAMMA, ")"),
                    color = "#EF6C00", fontface = "bold", size = 3.5) +
  labs(
    title    = paste0("Distribución de probabilidad máxima por comentario (máx. Gamma, K = ", K_FINAL, ")"),
    subtitle = paste0("n = ", nrow(asignacion), " comentarios | Mediana = ",
                      round(median(asignacion$Prob_Max), 3),
                      " | Sin tópico claro (<", UMBRAL_GAMMA, "): ",
                      round(100 * mean(asignacion$Prob_Max < UMBRAL_GAMMA), 1), "%"),
    x        = "Probabilidad máxima de tópico (máx. Gamma)",
    y        = "Frecuencia de comentarios"
  ) +
  theme_minimal(base_size = 11.5)

ggsave(file.path(RUTA_SALIDA, "08B_00_distribucion_gamma_max.png"),
       plot_hist_gamma, width = 9.5, height = 5.2, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# 3. MAPA MDS JENSEN-SHANNON (CON GGREPEL) Y BARRAS BETA
# ------------------------------------------------------------------------------
dist_js <- matrix(0, nrow = K_FINAL, ncol = K_FINAL)
eps <- 1e-12
for (i in seq_len(K_FINAL - 1)) {
  for (j in (i + 1):K_FINAL) {
    p <- phi[i, ] + eps; p <- p / sum(p)
    q <- phi[j, ] + eps; q <- q / sum(q)
    m <- 0.5 * (p + q)
    d <- sqrt(max(0.5 * sum(p * log2(p / m)) + 0.5 * sum(q * log2(q / m)), 0))
    dist_js[i, j] <- d; dist_js[j, i] <- d
  }
}

mds_coords  <- cmdscale(as.dist(dist_js), k = 2)
prevalencia <- round(colMeans(gamma) * 100, 1)

top5_wrap <- top_terminos %>%
  group_by(topic) %>%
  slice_head(n = 5) %>%
  summarise(
    top5_linea = paste0(paste(term[1:3], collapse = ", "), "\n", paste(term[4:5], collapse = ", ")),
    .groups = "drop"
  )

df_burbujas <- tibble(
  Topico = seq_len(K_FINAL), PC1 = mds_coords[, 1], PC2 = mds_coords[, 2], Prevalencia = prevalencia
) %>%
  left_join(mapa_topicos, by = "Topico") %>%
  left_join(top5_wrap, by = c("Topico" = "topic")) %>%
  mutate(
    Etiqueta_Plot = paste0(Etiqueta_Corta, " (", Prevalencia, "%)\n[", top5_linea, "]")
  )

plot_burbujas <- ggplot(df_burbujas, aes(x = PC1, y = PC2, size = Prevalencia, fill = Etiqueta_Corta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey65") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey65") +
  geom_point(shape = 21, color = "black", alpha = 0.85, stroke = 0.8) +
  geom_label_repel(
    aes(label = Etiqueta_Plot),
    size = 3.1,
    fontface = "bold",
    color = "grey15",
    fill = alpha("white", 0.88),
    lineheight = 0.95,
    box.padding = 1.1,
    point.padding = 0.9,
    min.segment.length = 0,
    segment.color = "grey45",
    seed = 1234,
    show.legend = FALSE
  ) +
  scale_fill_manual(values = paleta, guide = "none") +
  scale_size_area(max_size = 20, name = "Prevalencia (%)") +
  scale_x_continuous(expand = expansion(mult = 0.42)) +
  scale_y_continuous(expand = expansion(mult = 0.42)) +
  labs(
    title = paste0("Mapa de Burbujas: Distancias Intertópicas MDS Jensen-Shannon (K = ", K_FINAL, ")"),
    x = "Dimensión Principal 1 (PC1)", y = "Dimensión Principal 2 (PC2)"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(RUTA_SALIDA, "08B_01_mapa_burbujas_mds.png"),
       plot_burbujas, width = 11.5, height = 7.4, dpi = 300, bg = "white")

plot_beta <- top_terminos %>%
  left_join(mapa_topicos, by = c("topic" = "Topico")) %>%
  mutate(term = reorder_within(term, beta, Etiqueta_Corta)) %>%
  ggplot(aes(x = term, y = beta, fill = Etiqueta_Corta)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ Etiqueta_Corta, scales = "free", ncol = 2) +
  coord_flip() +
  scale_x_reordered() +
  scale_y_continuous(labels = function(x) gsub("\\.", ",", format(x, trim = TRUE, scientific = FALSE))) +
  scale_fill_manual(values = paleta) +
  labs(title = paste0("Términos más probables (Beta) por Tópico Latente (LDA, K = ", K_FINAL, ")"),
       x = "Lema", y = "Probabilidad (Beta)") +
  theme_minimal(base_size = 11.5)

ggsave(file.path(RUTA_SALIDA, "08B_02_barras_beta.png"),
       plot_beta, width = 12.5, height = ifelse(K_FINAL == 5, 10, 8), dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# 4. UNIÓN CON SENTIMIENTO Y CRUCES (SENTIMIENTO, ESCUELA, SEMESTRE Y DACA)
# ------------------------------------------------------------------------------
datos_sent <- read_csv2(file.path(RUTA_PARTE3, "datos_sentimientos_final.csv"), show_col_types = FALSE) %>%
  mutate(ID_Comentario = as.character(ID_Comentario)) %>%
  distinct(ID_Comentario, .keep_all = TRUE) %>%
  filter(Tipo_Comentario == "Comentario Útil")

niveles_sent <- c("Positivo", "Neutro / Descriptivo", "Mixto (elogio + queja)", "Negativo")

datos_consolidados <- datos_sent %>%
  mutate(Categoria_Sentimiento = factor(Categoria_Sentimiento, levels = niveles_sent)) %>%
  left_join(asignacion, by = "ID_Comentario") %>%
  left_join(mapa_topicos, by = c("Topico_Raw" = "Topico")) %>%
  mutate(
    Etiqueta_Corta_Estricta = if_else(
      is.na(Topico_Raw), NA_character_,
      if_else(Prob_Max >= UMBRAL_GAMMA, as.character(Etiqueta_Corta), "Sin tópico claro")
    )
  )

if ("Semestre" %in% names(datos_consolidados)) {
  niv_sem <- c("Primer semestre de 2024", "Segundo semestre de 2024", "Primer semestre de 2025")
  if (all(unique(na.omit(datos_consolidados$Semestre)) %in% niv_sem)) {
    datos_consolidados <- datos_consolidados %>% mutate(Semestre = factor(Semestre, levels = niv_sem))
  }
}

write_excel_csv2(datos_consolidados, file.path(RUTA_SALIDA, "08B_base_final_sentimiento_lda.csv"))

# Subconjunto con asignación temática clara (máx. Gamma >= UMBRAL_GAMMA)
base_cruce <- datos_consolidados %>% filter(!is.na(Topico_Estricto))

# 4A. Tópico x Sentimiento
cruce_sent <- base_cruce %>%
  count(Etiqueta_Topico, Etiqueta_Corta, Dimension_DACA, Categoria_Sentimiento, name = "n") %>%
  group_by(Etiqueta_Topico) %>%
  mutate(Total_Topico = sum(n), Porcentaje = round(100 * n / Total_Topico, 1)) %>%
  ungroup() %>%
  mutate(Etiqueta_Eje = paste0(Etiqueta_Corta, "\n(n = ", Total_Topico, ")"))

write_excel_csv2(cruce_sent, file.path(RUTA_SALIDA, "08B_tabla_topico_x_sentimiento.csv"))

colores_sent <- c(
  "Positivo"               = "#2E7D32",
  "Neutro / Descriptivo"   = "#9E9E9E",
  "Mixto (elogio + queja)" = "#EF6C00",
  "Negativo"               = "#C62828"
)

plot_cruce_sent <- ggplot(
  cruce_sent,
  aes(x = fct_rev(factor(Etiqueta_Eje, levels = unique(Etiqueta_Eje))),
      y = Porcentaje, fill = fct_rev(Categoria_Sentimiento))
) +
  geom_col(position = "stack", width = 0.65) +
  geom_text(aes(label = ifelse(Porcentaje >= 5, paste0(gsub("\\.", ",", sprintf("%.1f", Porcentaje)), "%"), "")),
            position = position_stack(vjust = 0.5), color = "white", fontface = "bold", size = 3.5) +
  coord_flip() +
  scale_fill_manual(values = colores_sent, name = "Sentimiento") +
  labs(
    title    = "Distribución de Sentimiento por Tópico Latente",
    subtitle = paste0("Comentarios con tópico claro (máx. Gamma >= ", gsub("\\.", ",", sprintf("%.2f", UMBRAL_GAMMA)), "; n = ", format(nrow(base_cruce), big.mark = "."), ")"),
    x = "Tópico Latente (LDA)", y = "Porcentaje de comentarios (%)"
  ) +
  theme_minimal(base_size = 11.5) +
  guides(fill = guide_legend(reverse = TRUE))

ggsave(file.path(RUTA_SALIDA, "08B_04_cruce_topico_sentimiento.png"),
       plot_cruce_sent, width = 12, height = 6.5, dpi = 300, bg = "white")

# 4B. Matriz DACA
plot_daca <- cruce_sent %>%
  mutate(Etiqueta_DACA = paste0(Etiqueta_Corta, "\n[DACA: ", Dimension_DACA, "]")) %>%
  ggplot(aes(x = Categoria_Sentimiento,
             y = fct_rev(factor(Etiqueta_DACA, levels = unique(Etiqueta_DACA))),
             fill = Porcentaje)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(gsub("\\.", ",", sprintf("%.1f", Porcentaje)), "%\n(n=", n, ")")), fontface = "bold", size = 3.5) +
  scale_fill_gradient(low = "#FFF8E1", high = "#E65100", name = "% en Tópico") +
  labs(
    title    = "Matriz de Mapeo: Tópicos LDA, Dimensiones DACA y Polaridad de Sentimiento",
    subtitle = paste0("Comentarios con tópico dominante claro (máx. Gamma >= ", UMBRAL_GAMMA, ", n = ", nrow(base_cruce), ")"),
    x = "Categoría de Sentimiento", y = "Tópico LDA y Dimensión DACA"
  ) +
  theme_minimal(base_size = 11.5)

ggsave(file.path(RUTA_SALIDA, "08B_03_matriz_mapeo_daca.png"),
       plot_daca, width = 12, height = 6.5, dpi = 300, bg = "white")

# 4C. Escuela x Tópico y Semestre x Tópico
if ("Escuela" %in% names(base_cruce)) {
  cruce_escuela <- base_cruce %>%
    count(Escuela, Etiqueta_Corta, name = "n") %>%
    group_by(Escuela) %>%
    mutate(Total = sum(n), Pct = round(100 * n / Total, 1)) %>%
    ungroup()
  write_excel_csv2(cruce_escuela, file.path(RUTA_SALIDA, "08B_tabla_escuela_x_topico.csv"))
  
  plot_escuela <- ggplot(cruce_escuela, aes(x = Etiqueta_Corta, y = reorder(Escuela, Total), fill = Pct)) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(aes(label = paste0(gsub("\\.", ",", sprintf("%.1f", Pct)), "%\n(n=", n, ")")), size = 2.9) +
    scale_fill_gradient(low = "#E3F2FD", high = "#1565C0", name = "% en Escuela") +
    labs(title = "Distribución de Tópicos Latentes por Escuela — Facultad de Ingeniería",
         x = "Tópico Latente (LDA)", y = "Escuela") +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(angle = 15, hjust = 1))
  
  ggsave(file.path(RUTA_SALIDA, "08B_05_heatmap_escuela_topico.png"),
         plot_escuela, width = 11.5, height = 7.5, dpi = 300, bg = "white")
}

if ("Semestre" %in% names(base_cruce)) {
  cruce_semestre <- base_cruce %>%
    count(Semestre, Etiqueta_Corta, name = "n") %>%
    group_by(Semestre) %>%
    mutate(Total = sum(n), Pct = round(100 * n / Total, 1)) %>%
    ungroup()
  write_excel_csv2(cruce_semestre, file.path(RUTA_SALIDA, "08B_tabla_semestre_x_topico.csv"))
  
  plot_semestre <- ggplot(cruce_semestre, aes(x = Etiqueta_Corta, y = Semestre, fill = Pct)) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(aes(label = paste0(gsub("\\.", ",", sprintf("%.1f", Pct)), "%\n(n=", n, ")")), size = 3.4) +
    scale_fill_gradient(low = "#E8F5E9", high = "#2E7D32", name = "% en Semestre") +
    labs(title = "Evolución Temporal de Tópicos Latentes por Periodo Académico",
         x = "Tópico Latente (LDA)", y = "Semestre") +
    theme_minimal(base_size = 11.5) +
    theme(axis.text.x = element_text(angle = 15, hjust = 1))
  
  ggsave(file.path(RUTA_SALIDA, "08B_06_heatmap_semestre_topico.png"),
         plot_semestre, width = 11, height = 5.2, dpi = 300, bg = "white")
}

# ------------------------------------------------------------------------------
# 5. RESUMEN EN CONSOLA + V DE CRAMÉR DESCRIPTIVA (SIN PRUEBAS INFERENCIALES)
# ------------------------------------------------------------------------------
calc_v_cramer <- function(tab) {
  chi_val <- unname(suppressWarnings(chisq.test(tab, correct = FALSE)$statistic))
  n_tot   <- sum(tab)
  k_min   <- min(nrow(tab) - 1, ncol(tab) - 1)
  sqrt(chi_val / (n_tot * k_min))
}

resumen_daca <- cruce_sent %>%
  select(Etiqueta_Corta, Dimension_DACA, Total_Topico, Categoria_Sentimiento, Porcentaje) %>%
  pivot_wider(names_from = Categoria_Sentimiento, values_from = Porcentaje, values_fill = 0) %>%
  mutate(
    Pct_Corpus         = round(100 * Total_Topico / sum(Total_Topico), 1),
    Alerta_Critica_Pct = round(Negativo + `Mixto (elogio + queja)`, 1),
    N_Criticos         = round(Total_Topico * Alerta_Critica_Pct / 100),
    Share_Criticos     = round(100 * N_Criticos / sum(N_Criticos), 1),
    Razon_Conc_Crit    = round(Share_Criticos / Pct_Corpus, 2)
  )

write_excel_csv2(resumen_daca, file.path(RUTA_SALIDA, "08B_tabla_mapeo_daca.csv"))

cat("\n================= TABLA MAESTRA PARA LATEX (n =", nrow(base_cruce), ") =================\n")
print(resumen_daca, n = Inf, width = Inf)

tab_sent <- table(base_cruce$Etiqueta_Corta, base_cruce$Categoria_Sentimiento)
v_sent   <- calc_v_cramer(tab_sent)
cat(sprintf("\nV de Cramér descriptiva (Tópico x Sentimiento, 5x4): V = %.3f\n", v_sent))

if ("Semestre" %in% names(base_cruce)) {
  tab_sem <- table(base_cruce$Semestre, base_cruce$Etiqueta_Corta)
  v_sem   <- calc_v_cramer(tab_sem)
  cat(sprintf("V de Cramér descriptiva (Semestre x Tópico, 3x5)  : V = %.3f\n", v_sem))
  print(cruce_semestre, n = Inf)
}

if ("Escuela" %in% names(base_cruce)) {
  tab_esc <- table(base_cruce$Escuela, base_cruce$Etiqueta_Corta)
  v_esc   <- calc_v_cramer(tab_esc)
  cat(sprintf("V de Cramér descriptiva (Escuela x Tópico, 12x5)  : V = %.3f\n", v_esc))
}

save(modelo_final, phi, gamma, top_terminos, asignacion, df_burbujas, K_FINAL, UMBRAL_GAMMA,
     file = file.path(RUTA_SALIDA, paste0("modelo_lda_k", K_FINAL, "_alpha", ALPHA_GIBBS, ".RData")))

# Ver los 3 comentarios con mayor probabilidad gamma por cada tópico (K = 5)
col_texto <- intersect(
  c("Texto_Anonimo", "Comentario_Plano", "Comentario_Normalizado"),
  names(base_cruce)
)[1]

ejemplos_topicos <- base_cruce %>%
  group_by(Topico_Estricto, Etiqueta_Corta) %>%
  slice_max(Prob_Max, n = 3, with_ties = FALSE) %>%
  ungroup() %>%
  select(Topico_Estricto, Etiqueta_Corta, Prob_Max, Categoria_Sentimiento, Texto = all_of(col_texto))

for (t in 1:5) {
  cat("\n================ TÓPICO", t, "================\n")
  sub <- filter(ejemplos_topicos, Topico_Estricto == t)
  for (i in seq_len(nrow(sub))) {
    cat(sprintf("[%d] gamma=%.3f | %s:\n%s\n\n",
                i, sub$Prob_Max[i], sub$Categoria_Sentimiento[i], sub$Texto[i]))
  }
}

message("✅ SCRIPT 008B COMPLETADO en: ", RUTA_SALIDA)