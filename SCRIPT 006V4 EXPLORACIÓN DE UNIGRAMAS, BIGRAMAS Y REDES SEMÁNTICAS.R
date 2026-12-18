# ==============================================================================
# SCRIPT 006V4: EXPLORACIÓN DE UNIGRAMAS, BIGRAMAS Y REDES SEMÁNTICAS
# ==============================================================================

library(tidyverse)
library(readr)
library(tidytext)
library(wordcloud)
library(RColorBrewer)
library(igraph)
library(ggraph)
library(tm)

# ------------------------------------------------------------------------------
# 1. CARGA DE DATOS Y FILTRADO
# ------------------------------------------------------------------------------
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_lematizados_maestro.csv"
datos_lematizados <- read_csv2(ruta_entrada, show_col_types = FALSE)

datos_utiles <- datos_lematizados %>%
  filter(Tipo_Comentario == "Comentario Útil")

# ------------------------------------------------------------------------------
# 2. DEFINICIÓN DE STOPWORDS (SEPARADAS PARA NUBE vs. BIGRAMAS)
# ------------------------------------------------------------------------------
stopwords_es <- chartr("áéíóúüñ", "aeiouun", stopwords("spanish"))

stopwords_extra <- c(
  "hacer", "ser", "tener", "haber", "estar", "poder", "deber", "ir",
  "ninguna", "ninguno", "nada", "observacion", "observaciones"
)

# Stopwords base (mantiene intactas las redes de bigramas de la sección 4 y 5)
mis_stopwords <- unique(c(stopwords_es, stopwords_extra))

# Segunda pasada de depuración SOLO para unigramas y nube de palabras:
# elimina conectores residuales, verbos vacíos, dominio omnipresente y lemas truncados
stopwords_nube_extra <- c(
  # Conectores, adverbios y muletillas residuales
  "asi", "embargo", "mismo", "siempre", "aun", "tambien", "solo", "mas", "menos",
  "pues", "aunque", "ademas", "tal", "medio", "caso", "cosa", "vez", "resto",
  "lado", "hecho", "parte", "tipo", "gracia", "gracias", "favor", "realmente",
  "incluso", "despues", "primero", "ultimo", "mayor", "nuevo", "diferente",
  "posible", "general", "cuanto", "pesar", "respecto",
  # Verbos genéricos sin carga temática
  "dar", "ver", "decir", "saber", "parecer", "querer", "dejar", "poner",
  "quedar", "llevar", "pasar", "seguir", "tomar", "usar", "llegar", "tratar",
  "gustar", "contar", "hablar", "creer", "esperar", "pensar", "notar", "utilizar",
  # Lemas truncados / artefactos de udpipe sobre texto sin tildes
  "adema", "bue", "deberiar", "podrio", "gustario", "teniar", "estariar",
  "serio", "parecio", "cumplio" "habiar",
  # Términos institucionales omnipresentes (coherente con 005V2)
  "curso", "clase", "materia", "asignatura", "docente", "profesor", "semestre",
  "estudiante", "universidad", "facultad", "escuela"
)

mis_stopwords_nube <- unique(c(mis_stopwords, stopwords_nube_extra))

# ------------------------------------------------------------------------------
# 3. ANÁLISIS DE UNIGRAMAS Y NUBE DE PALABRAS (DEPURADA)
# ------------------------------------------------------------------------------
datos_unigramas <- datos_utiles %>%
  unnest_tokens(palabra, Texto_Procesado) %>%
  mutate(
    # Unificar tildes devueltas por udpipe (ej. evaluación -> evaluacion)
    palabra = chartr("áéíóúüñ", "aeiouun", palabra),
    # Corregir lemas deformados con valor temático real
    palabra = recode(
      palabra,
      "diapositivo"         = "diapositiva",
      "oportunidad_mejorar" = "oportunidad_mejora"
    )
  ) %>%
  filter(!palabra %in% mis_stopwords_nube) %>%
  filter(!str_detect(palabra, "^[0-9]+$")) %>%
  filter(nchar(palabra) > 2)

frecuencia_palabras <- datos_unigramas %>%
  count(palabra, sort = TRUE)

# Revisión rápida en consola del Top 30 para confirmar que no quedó ruido
cat("\n--- TOP 30 LEMAS LIMPIOS PARA LA NUBE ---\n")
print(head(frecuencia_palabras, 30), n = 30)

ruta_nube <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3/nube_palabras_utiles.png"
if (!dir.exists(dirname(ruta_nube))) dir.create(dirname(ruta_nube), recursive = TRUE)
png(ruta_nube, width = 1800, height = 1400, res = 250)
set.seed(1234)
wordcloud(
  words        = frecuencia_palabras$palabra,
  freq         = frecuencia_palabras$n,
  min.freq     = 5,
  max.words    = 180,
  random.order = FALSE,
  rot.per      = 0.20,
  scale        = c(4.5, 0.6),
  colors       = brewer.pal(8, "Dark2")
)
dev.off()

# ------------------------------------------------------------------------------
# 4. ANÁLISIS DE BIGRAMAS SOBRE TEXTO NORMALIZADO (SIN CAMBIOS)
# ------------------------------------------------------------------------------
datos_bigramas <- datos_utiles %>%
  unnest_tokens(bigrama, Comentario_Normalizado, token = "ngrams", n = 2) %>%
  filter(!is.na(bigrama))

bigramas_limpios <- datos_bigramas %>%
  separate(bigrama, c("palabra1", "palabra2"), sep = " ") %>%
  filter(!palabra1 %in% mis_stopwords) %>%
  filter(!palabra2 %in% mis_stopwords) %>%
  filter(!str_detect(palabra1, "^[0-9]+$")) %>%
  filter(!str_detect(palabra2, "^[0-9]+$")) %>%
  filter(nchar(palabra1) > 2) %>%
  filter(nchar(palabra2) > 2) %>%
  unite(bigrama, palabra1, palabra2, sep = " ")

frecuencia_bigramas <- bigramas_limpios %>% count(bigrama, sort = TRUE)

# ------------------------------------------------------------------------------
# 5. CONSTRUCCIÓN DE RED Y GRAFO DE BIGRAMAS (SIN CAMBIOS)
# ------------------------------------------------------------------------------
red_bigramas <- bigramas_limpios %>%
  separate(bigrama, c("palabra1", "palabra2"), sep = " ") %>%
  count(palabra1, palabra2, sort = TRUE) %>%
  filter(n >= 30)

grafo <- graph_from_data_frame(red_bigramas, directed = FALSE)

grafico_bigramas <- ggraph(grafo, layout = "fr") +
  geom_edge_link(aes(width = n), alpha = 0.5, colour = "#93C5FD") +
  geom_node_point(color = "#F43F5E", size = 4.5) +
  geom_node_label(
    aes(label = name),
    repel = TRUE,
    size = 3.8,
    color = "#1E293B",
    fill = "#FFFFFF80",
    label.padding = unit(0.15, "lines"),
    label.size = 0.2
  ) +
  scale_edge_width(range = c(0.4, 2.2)) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    plot.title = element_text(
      size = 16, face = "bold", color = "#334155",
      hjust = 0.5, margin = margin(b = 10)
    )
  ) +
  ggtitle("Red de Bigramas Frecuentes en Comentarios Útiles")

ruta_red <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3/red_bigramas_utiles.png"
ggsave(filename = ruta_red, plot = grafico_bigramas, width = 14, height = 10, dpi = 300)

# ------------------------------------------------------------------------------
# 6. EXPORTACIÓN DE TABLAS DE FRECUENCIAS
# ------------------------------------------------------------------------------
write_excel_csv2(frecuencia_palabras, "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3/frecuencia_palabras_utiles.csv")
write_excel_csv2(frecuencia_bigramas, "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3/frecuencia_bigramas_utiles.csv")

message("✅ SCRIPT 006V4 COMPLETADO. Revisa la nueva nube depurada en PARTE 3.")