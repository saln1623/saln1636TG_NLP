# ==============================================================================
# SCRIPT 005V2: ANOTACIÓN MORFOSINTÁCTICA (POS TAGGING) Y LEMATIZACIÓN
# ==============================================================================
# Proyecto: Trabajo de Grado - NLP Evaluaciones Docentes
# Autor: Santiago López Narváez
# Descripción: Aplica el modelo lingüístico Udpipe (Español) para extraer lemmas.
#              Conserva NOUN, ADJ, ADV y VERB. Implementa filtro seguro de nombres
#              y stopwords contextuales justificadas metodológicamente.
#
# 📥 ENTRADA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_normalizados_utiles.csv"
#
# 📤 SALIDA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_lematizados_maestro.csv"
# ==============================================================================

library(tidyverse)
library(readr)
library(tidytext)
library(udpipe)

# ------------------------------------------------------------------------------
# 1. CARGA DE DATOS NORMALIZADOS (¡CORREGIDO!)
# ------------------------------------------------------------------------------
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_normalizados_utiles.csv"

message("Cargando corpus normalizado...")
datos_utiles <- read_csv2(ruta_entrada, show_col_types = FALSE)

# ------------------------------------------------------------------------------
# 2. MODELO DE LENGUAJE (UDPIPE ESPAÑOL)
# ------------------------------------------------------------------------------
message("Cargando modelo gramatical udpipe...")
info_modelo <- udpipe_download_model(language = "spanish")
modelo_es <- udpipe_load_model(file = info_modelo$file_model)

# ------------------------------------------------------------------------------
# 3. ANOTACIÓN MORFOSINTÁCTICA Y LEMATIZACIÓN SOBRE TEXTO NORMALIZADO (¡CORREGIDO!)
# ------------------------------------------------------------------------------
message("Ejecutando anotación lingüística por comentario individual...")

anotacion <- udpipe_annotate(
  modelo_es, 
  x = datos_utiles$Comentario_Normalizado, # <-- AHORA LEE EL TEXTO CON EL DICCIONARIO APLICADO
  doc_id = datos_utiles$ID_Comentario
)
df_anotado <- as.data.frame(anotacion)

# ------------------------------------------------------------------------------
# 4. FILTRADO POS Y DICCIONARIO DE STOPWORDS CONTEXTUALES JUSTIFICADO
# ------------------------------------------------------------------------------
message("Filtrando categorías gramaticales útiles (Sustantivos, Adjetivos, Adverbios, Verbos)...")

stopwords_contexto <- c(
  "profesor", "profe", "clase", "materia", "asignatura", 
  "estudiante", "alumno", "universidad", "valle", "univalle",
  "docente", "semestre", "ingenieria", "facultad", "hacer",
  "vez", "ser", "así", "solo", "aunque", "parte", "puede",
  "ma", "ya", "mas", "tan", "pues"
)

datos_finales_nlp <- df_anotado %>%
  filter(upos %in% c("NOUN", "ADJ", "ADV", "VERB")) %>%
  filter(!lemma %in% stopwords_contexto) %>%
  filter(nchar(lemma) > 2) %>%
  group_by(doc_id) %>%
  summarise(Texto_Procesado = str_c(lemma, collapse = " "), .groups = "drop") %>%
  rename(ID_Comentario = doc_id)

# ------------------------------------------------------------------------------
# 5. INTEGRACIÓN Y EXPORTACIÓN DEL CORPUS LEMATIZADO
# ------------------------------------------------------------------------------
base_lematizada_maestro <- datos_utiles %>%
  inner_join(datos_finales_nlp, by = "ID_Comentario") %>%
  filter(!is.na(Texto_Procesado) & Texto_Procesado != "")

ruta_salida <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_lematizados_maestro.csv"
if (!dir.exists(dirname(ruta_salida))) dir.create(dirname(ruta_salida), recursive = TRUE)
write_excel_csv2(base_lematizada_maestro, file = ruta_salida)

message(paste("✅ SCRIPT 005 COMPLETADO. Corpus lematizado exportado a PARTE 2."))