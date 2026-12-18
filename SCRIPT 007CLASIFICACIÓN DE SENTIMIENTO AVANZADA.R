# ==============================================================================
# SCRIPT 007: CLASIFICACIÓN DE SENTIMIENTO AVANZADA (LÉXICO + NEGACIONES) Y LDA
# Autor: Santiago López Narváez (Trabajo de Grado)
# Propósito: Evaluar sentimiento superando el sesgo del lenguaje académico formal
# ==============================================================================

library(tidyverse)
library(readr)
library(tidytext)
library(topicmodels)
library(ggplot2)

# ------------------------------------------------------------------------------
# 1. CARGA DE DATOS
# ------------------------------------------------------------------------------
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_lematizados_maestro.csv"

message("Cargando corpus maestro lematizado...")
datos_maestro <- read_csv2(ruta_entrada, show_col_types = FALSE) %>%
  filter(Tipo_Comentario == "Comentario Útil")

# ------------------------------------------------------------------------------
# 2. LÉXICO HEURÍSTICO DE DOMINIO (CONTEXTO UNIVERSITARIO)
# ------------------------------------------------------------------------------
# Este diccionario ignora palabras de relleno y se concentra en adjetivos y verbos de impacto.
lexico_univalle <- tibble(
  palabra = c(
    # POSITIVOS CLAROS
    "excelente", "buen", "buena", "bueno", "agradable", "dominio_tema", "claridad", 
    "dedicado", "apasionado", "respetuoso", "puntual", "recomendar", "preparado", 
    "dinamico", "comprensivo", "justo", "paciente", "amablemente", "valioso",
    "estupendo", "estupenda", "efectivo", "efectiva", "idoneo", "idonea",
    
    # NEGATIVOS CLÁSICOS
    "malo", "mala", "pesimo", "pesima", "aburrido", "desorganizado", "injusto", 
    "arrogante", "grosero", "impuntual", "enredado", "perder", "cancelar", 
    "confuso", "desinteres", "monotono", "incomoda", "incomodo", "insegura", 
    "inseguro", "temerosa", "temeroso", "condescendiente", "juzgados", 
    "juzgado", "estres",
    
    # NEGATIVOS ACADÉMICOS
    "excesivamente", "tradicional", "innecesario", "dificultar", "dificultaban", 
    "escaso", "escasa", "preocupacion", "incertidumbre", "limitar", "faltante", 
    "retraso", "desvirtuo", "desvirtua", "queja", "inconformidad", "extenso"
  ),
  puntaje_base = c(
    rep(2, 25),    # Positivos
    rep(-2, 26),   # Negativos Clásicos
    rep(-3, 17)    # Negativos Académicos
  )
)

# Palabras que invierten el significado
negaciones <- c("no", "nunca", "ni", "nada", "sin", "tampoco", "falta")

# Patrones para penalizar quejas explícitas y contrastes
patron_queja <- paste(c(
  "\\bno\\s+(fue|fueron|se|hay|han|ha|alcanz|entreg|explic|respond|dio|dan|da|permit|cumpl|recib)\\w*",
  "\\b(escas|insuficien|innecesari|excesiv|deficien|incertidumbre|preocupa|desvirtu|dificult|limit|retras|tard)\\w*",
  "\\bfuera\\s+(de\\s+)?(plazo|tiempo)",
  "\\b(aun|todavia)\\s+no\\b",
  "\\btampoco\\b",
  "\\b(falt|pierd|perdi|restand)\\w*",
  "\\bpoc[oa]s?\\b",
  "\\b(deberia|debia|debe|deben|necesita)\\w*"
), collapse = "|")

patron_contraste <- "\\b(sin embargo|aunque|pero|no obstante|por otro lado|a pesar)\\b"

# ------------------------------------------------------------------------------
# 3. CÁLCULO DE POLARIDAD CON INVERSIÓN POR NEGACIÓN
# ------------------------------------------------------------------------------
message("Calculando polaridad con inversión por negación (lag)...")

sentimiento_comentarios <- datos_maestro %>%
  select(ID_Comentario, Comentario_Normalizado) %>%
  unnest_tokens(palabra, Comentario_Normalizado) %>%
  group_by(ID_Comentario) %>%
  mutate(palabra_anterior = lag(palabra, default = "")) %>%
  ungroup() %>%
  inner_join(lexico_univalle, by = "palabra") %>%
  mutate(
    # Si detecta un "no" antes de la palabra, invierte el puntaje
    puntaje_final = if_else(palabra_anterior %in% negaciones, puntaje_base * -1, puntaje_base)
  ) %>%
  group_by(ID_Comentario) %>%
  summarise(
    Puntaje_Lexico = sum(puntaje_final),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 4. CLASIFICACIÓN CON PENALIZACIÓN Y PATRONES
# ------------------------------------------------------------------------------
datos_clasificados <- datos_maestro %>%
  left_join(sentimiento_comentarios, by = "ID_Comentario") %>%
  mutate(
    Puntaje_Lexico = coalesce(Puntaje_Lexico, 0),
    n_palabras = str_count(Comentario_Normalizado, "\\S+"),
    
    # Penalizar la longitud para evitar que comentarios largos sumen mucho por azar
    Puntaje_Norm = Puntaje_Lexico / sqrt(pmax(n_palabras, 1)),
    
    # Patrones adicionales
    N_Quejas = str_count(Comentario_Normalizado, patron_queja) +
      (str_count(Comentario_Normalizado, "oportunidad_mejora") * 2),
    Tiene_Contraste = str_detect(Comentario_Normalizado, patron_contraste),
    
    # Puntaje final
    Puntaje_Neto = Puntaje_Norm - (0.5 * N_Quejas),
    
    Categoria_Sentimiento = case_when(
      Puntaje_Neto < -0.5                          ~ "Negativo",
      Puntaje_Neto >  0.5 & N_Quejas == 0          ~ "Positivo",
      Tiene_Contraste & N_Quejas >= 1              ~ "Mixto (elogio + queja)",
      TRUE                                         ~ "Neutro / Descriptivo"
    )
  )

cat("\n=======================================================\n")
cat("DISTRIBUCIÓN DE SENTIMIENTO (LÉXICO HEURÍSTICO DE DOMINIO)\n")
print(round(prop.table(table(datos_clasificados$Categoria_Sentimiento)) * 100, 2))
cat("=======================================================\n\n")



# ------------------------------------------------------------------------------
# 5. VISUALIZACIÓN Y EXPORTACIÓN
# ------------------------------------------------------------------------------
ruta_salida_parte3 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
if (!dir.exists(ruta_salida_parte3)) dir.create(ruta_salida_parte3, recursive = TRUE)

# Exportar base clasificada
write_excel_csv2(
  datos_clasificados,
  file.path(ruta_salida_parte3, "datos_sentimientos_final.csv")
)

# Gráfico de distribución general de sentimiento (Figura 10)
orden_sent <- c(
  "Mixto (elogio + queja)",
  "Negativo",
  "Positivo",
  "Neutro / Descriptivo"
)

resumen_sent <- datos_clasificados %>%
  count(Categoria_Sentimiento, name = "n") %>%
  mutate(
    Pct = 100 * n / sum(n),
    Etiqueta = paste0(
      gsub("\.", ",", sprintf("%.1f", Pct)), "% (n = ",
      format(n, big.mark = ".", decimal.mark = ",", trim = TRUE), ")"
    ),
    Categoria_Sentimiento = factor(Categoria_Sentimiento, levels = orden_sent)
  )

colores_sent <- c(
  "Neutro / Descriptivo"   = "#9E9E9E",
  "Positivo"               = "#2E7D32",
  "Negativo"               = "#C62828",
  "Mixto (elogio + queja)" = "#EF6C00"
)

grafico_sent <- ggplot(resumen_sent, aes(x = Categoria_Sentimiento, y = Pct, fill = Categoria_Sentimiento)) +
  geom_col(width = 0.62, show.legend = FALSE) +
  geom_text(aes(label = Etiqueta), hjust = -0.06, fontface = "bold", size = 3.8, color = "#111111") +
  coord_flip() +
  scale_fill_manual(values = colores_sent) +
  scale_y_continuous(limits = c(0, 62), breaks = seq(0, 60, 20)) +
  labs(
    title    = "Distribución General de Sentimiento en Evaluación Docente",
    subtitle = "Método: Léxico Heurístico de Dominio con Inversión de Negación y Reglas de Contraste",
    x        = "Categoría de Sentimiento",
    y        = "Porcentaje de Comentarios (%)"
  ) +
  theme_minimal(base_size = 11.5)

ggsave(
  file.path(ruta_salida_parte3, "07_distribucion_sentimiento_lexico.png"),
  plot = grafico_sent, width = 10, height = 5.2, dpi = 300, bg = "white"
)

message("✅ SCRIPT 007 COMPLETADO. Resultados guardados en PARTE 3.")
