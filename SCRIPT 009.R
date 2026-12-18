library(tidyverse)
library(tidytext)
library(topicmodels)

RUTA_PARTE3 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
RUTA_SALIDA <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 4/LDA_RESULTADOS"
if (!dir.exists(RUTA_SALIDA)) dir.create(RUTA_SALIDA, recursive = TRUE)
load(file.path(RUTA_SALIDA, "candidatos_lda_k2_k10.RData"))

for (k_ver in c(3, 4, 5)) {
  m   <- resultados_k$modelo[[which(resultados_k$K == k_ver)]]
  gam <- posterior(m)$topics
  pm  <- apply(gam, 1, max)
  
  cat("\n============================================================\n")
  cat(sprintf("K = %d | Mediana max(gamma) = %.3f | <0.40: %.1f%% | <0.50: %.1f%%\n",
              k_ver, median(pm), 100 * mean(pm < 0.40), 100 * mean(pm < 0.50)))
  cat("============================================================\n")
  
  tidy(m, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = 12, with_ties = FALSE) %>%
    summarise(terminos = paste(term, collapse = ", "), .groups = "drop") %>%
    print(n = Inf, width = Inf)
}
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Sensibilidad de umbral y lambda
base_aud <- read_csv2(file.path(RUTA_PARTE3, "datos_sentimientos_final.csv"), show_col_types = FALSE)
eval_sens <- function(df, escenario, umbral = 0.5, lam = 0.5) {
  S <- df$Puntaje_Norm - lam * df$N_Quejas
  cat_s <- factor(
    case_when(
      S < -umbral                           ~ "Negativo",
      df$Tiene_Contraste & df$N_Quejas >= 1 ~ "Mixto",
      S > umbral & df$N_Quejas == 0         ~ "Positivo",
      TRUE                                  ~ "Neutro"
    ),
    levels = c("Positivo", "Neutro", "Mixto", "Negativo")
  )
  
  props <- round(as.numeric(prop.table(table(cat_s)) * 100), 2)
  tibble(
    Escenario = escenario,
    Categoria = levels(cat_s),
    Porcentaje = props
  )
}

# Evaluar los 5 escenarios
df_sens <- bind_rows(
  eval_sens(base_aud, "Base (umbral=0.50, \u03bb=0.50)",       0.50, 0.50),
  eval_sens(base_aud, "Umbral estrecho (0.30, \u03bb=0.50)",   0.30, 0.50),
  eval_sens(base_aud, "Umbral estricto (0.70, \u03bb=0.50)",   0.70, 0.50),
  eval_sens(base_aud, "Penalizaci\u00f3n menor (0.50, \u03bb=0.25)", 0.50, 0.25),
  eval_sens(base_aud, "Penalizaci\u00f3n mayor (0.50, \u03bb=0.75)", 0.50, 0.75)
)

# Tabla resumen en consola (con Alerta Crítica = Negativo + Mixto)
tabla_sens <- df_sens %>%
  pivot_wider(names_from = Categoria, values_from = Porcentaje) %>%
  mutate(Alerta_Critica = round(Negativo + Mixto, 2))

print(tabla_sens)

# Orden de escenarios y categorías para el gráfico
orden_escenarios <- rev(unique(df_sens$Escenario))
df_sens <- df_sens %>%
  mutate(
    Escenario = factor(Escenario, levels = orden_escenarios),
    Categoria = factor(Categoria, levels = c("Negativo", "Mixto", "Neutro", "Positivo"))
  )

# Etiquetas de Alerta Crítica al lado derecho de cada barra
etiquetas_crit <- tabla_sens %>%
  mutate(
    Escenario = factor(Escenario, levels = orden_escenarios),
    etiqueta  = paste0("Cr\u00edtica: ", sprintf("%.1f%%", Alerta_Critica))
  )

# Gráfico de barras apiladas horizontales
p_sens <- ggplot(df_sens, aes(x = Porcentaje, y = Escenario, fill = Categoria)) +
  geom_col(width = 0.65, color = "white", linewidth = 0.4) +
  geom_text(
    aes(label = ifelse(Porcentaje >= 4.5, sprintf("%.1f%%", Porcentaje), "")),
    position = position_stack(vjust = 0.5),
    color = "white", fontface = "bold", size = 3.3
  ) +
  geom_text(
    data = etiquetas_crit,
    aes(x = 101.5, y = Escenario, label = etiqueta),
    inherit.aes = FALSE, hjust = 0, size = 3.3, fontface = "bold", color = "#922B21"
  ) +
  scale_fill_manual(
    values = c(
      "Positivo" = "#2E7D32",
      "Neutro"   = "#95A5A6",
      "Mixto"    = "#E67E22",
      "Negativo" = "#C0392B"
    ),
    breaks = c("Positivo", "Neutro", "Mixto", "Negativo")
  ) +
  scale_x_continuous(limits = c(0, 118), breaks = seq(0, 100, 20), expand = c(0.01, 0)) +
  labs(
    title = "An\u00e1lisis de sensibilidad del clasificador de sentimiento",
    subtitle = "Variaci\u00f3n de la distribuci\u00f3n porcentual seg\u00fan umbral de decisi\u00f3n y penalizaci\u00f3n (\u03bb)",
    x = "Porcentaje de comentarios (%)",
    y = NULL,
    fill = "Categor\u00eda"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(color = "#555555", size = 10),
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_sens)
ggsave(file.path(RUTA_SALIDA, "07_sensibilidad_umbral_lambda.png"), plot = p_sens,
       width = 10.5, height = 5.0, dpi = 300, bg = "white")

message("✅ Análisis de sensibilidad guardado en: ", file.path(RUTA_SALIDA, "07_sensibilidad_umbral_lambda.png"))


library(dplyr)
library(ggplot2)

set.seed(1234)
n_sim <- 1500

# Función base en R para muestrear Dirichlet simétrica (K = 3) usando Gamma
rdirichlet_3 <- function(n, alpha) {
  m <- matrix(rgamma(n * 3, shape = alpha, rate = 1), ncol = 3)
  m / rowSums(m)
}

# Vértices del triángulo equilátero (símplex 2D)
v1 <- c(0.0, 0.0)
v2 <- c(1.0, 0.0)
v3 <- c(0.5, sqrt(3) / 2)

configs <- tibble(
  alpha = c(0.25, 1.00, 5.00),
  panel = c(
    "\u03b1 = 0.25 (disperso, usado en el estudio)\nMasa concentrada en v\u00e9rtices",
    "\u03b1 = 1.00 (uniforme)\nTodas las mezclas equiprobables",
    "\u03b1 = 5.00 (concentrado)\nMezclas balanceadas en el centro"
  ),
  color = c("#1F4E79", "#2E7D32", "#C0392B")
)

# Simular puntos y proyectarlos al símplex
puntos_list <- lapply(seq_len(nrow(configs)), function(i) {
  a <- configs$alpha[i]
  s <- rdirichlet_3(n_sim, a)
  tibble(
    x     = s[, 1] * v1[1] + s[, 2] * v2[1] + s[, 3] * v3[1],
    y     = s[, 1] * v1[2] + s[, 2] * v2[2] + s[, 3] * v3[2],
    max_t = apply(s, 1, max),
    panel = configs$panel[i]
  )
})

df_pts <- bind_rows(puntos_list) %>%
  mutate(panel = factor(panel, levels = configs$panel))

df_med <- df_pts %>%
  group_by(panel) %>%
  summarise(
    med = median(max_t),
    etiqueta = paste0("Mediana m\u00e1x(\u03b8) = ", sprintf("%.3f", med)),
    .groups = "drop"
  )

# Borde del triángulo y cuadrícula interna (0.25, 0.50, 0.75)
borde <- tibble(x = c(v1[1], v2[1], v3[1], v1[1]),
                y = c(v1[2], v2[2], v3[2], v1[2]))

grid_lines <- bind_rows(lapply(c(0.25, 0.50, 0.75), function(g) {
  bind_rows(
    tibble(x = (1 - g) * v1[1] + g * v3[1], y = (1 - g) * v1[2] + g * v3[2],
           xend = (1 - g) * v2[1] + g * v3[1], yend = (1 - g) * v2[2] + g * v3[2]),
    tibble(x = g * v1[1] + (1 - g) * v2[1], y = g * v1[2] + (1 - g) * v2[2],
           xend = g * v1[1] + (1 - g) * v3[1], yend = g * v1[2] + (1 - g) * v3[2]),
    tibble(x = g * v2[1] + (1 - g) * v1[1], y = g * v2[2] + (1 - g) * v1[2],
           xend = g * v2[1] + (1 - g) * v3[1], yend = g * v2[2] + (1 - g) * v3[2])
  )
}))

colores_panel <- setNames(configs$color, configs$panel)

p_dir <- ggplot() +
  geom_segment(data = grid_lines, aes(x = x, y = y, xend = xend, yend = yend),
               color = "#CCCCCC", linewidth = 0.4, linetype = "dashed") +
  geom_path(data = borde, aes(x = x, y = y), color = "#333333", linewidth = 0.8) +
  geom_point(data = df_pts, aes(x = x, y = y, color = panel),
             size = 0.9, alpha = 0.35, show.legend = FALSE) +
  annotate("text", x = v1[1] - 0.03, y = v1[2] - 0.06,
           label = "T\u00f3pico 1\n(1, 0, 0)", size = 3.0, fontface = "bold", vjust = 1) +
  annotate("text", x = v2[1] + 0.03, y = v2[2] - 0.06,
           label = "T\u00f3pico 2\n(0, 1, 0)", size = 3.0, fontface = "bold", vjust = 1) +
  annotate("text", x = v3[1], y = v3[2] + 0.04,
           label = "T\u00f3pico 3 (0, 0, 1)", size = 3.0, fontface = "bold", vjust = 0) +
  geom_label(data = df_med, aes(x = 0.5, y = -0.22, label = etiqueta),
             size = 3.1, fill = "#F4F6F7", color = "#2C3E50", label.size = 0.3) +
  scale_color_manual(values = colores_panel) +
  facet_wrap(~ panel, nrow = 1) +
  coord_equal(xlim = c(-0.18, 1.18), ylim = c(-0.28, 1.02), clip = "off") +
  labs(
    title = "Efecto del par\u00e1metro sim\u00e9trico de concentraci\u00f3n \u03b1 en una distribuci\u00f3n Dirichlet (K = 3)"
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 12.5, margin = margin(b = 12)),
    strip.text = element_text(face = "bold", size = 9.5, margin = margin(b = 8)),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_dir)
ggsave(file.path(RUTA_SALIDA, "fig_dirichlet_simulada.png"), plot = p_dir,
       width = 13.0, height = 4.5, dpi = 300, bg = "white")