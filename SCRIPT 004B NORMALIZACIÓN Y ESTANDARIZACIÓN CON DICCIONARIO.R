# ==============================================================================
# SCRIPT 004B: NORMALIZACIÓN Y ESTANDARIZACIÓN CON DICCIONARIO
# Autor: Santiago (Trabajo de Grado)
# Propósito: Reemplazar frases complejas y jerga juvenil ANTES de lematizar
# ==============================================================================

library(tidyverse)
library(readxl)
library(readr)
library(stringr)

message("Cargando datos anonimizados y diccionario de equivalencias...")

# 1. RUTA DE ARCHIVOS
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_anonimizados_utiles.csv"
ruta_diccionario <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/NLP DATOS/diccionario_equivalencias.xlsx"
ruta_salida <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_normalizados_utiles.csv"

# 2. CARGA DE DATOS
datos_utiles <- read_csv2(ruta_entrada, show_col_types = FALSE)

# Carga de hojas del Excel de equivalencias
dic_frases <- read_excel(ruta_diccionario, sheet = "Diccionario_Frases")
dic_palabras <- read_excel(ruta_diccionario, sheet = "Diccionario_Palabras")

# 3. REEMPLAZO 1: FRASES COMPUESTAS (N-gramas completos)
# Se aplica sobre la cadena de texto completa antes de tokenizar
mapa_frases <- setNames(dic_frases$Reemplazo, dic_frases$Expresion)

datos_procesados <- datos_utiles %>%
  mutate(
    # Minúsculas iniciales
    Texto_Base = str_to_lower(Comentario_Anonimizado),
    # Reemplazo de expresiones de varias palabras ("una dura" -> "excelente")
    Texto_Frases_OK = str_replace_all(Texto_Base, mapa_frases)
  )

# 4. REEMPLAZO 2: PALABRAS Y MODISMOS INDIVIDUALES
# Creamos un vector de reemplazo con límites de palabra (\b) para evitar sustituciones parciales
patrones_palabras <- paste0("\\b", dic_palabras$Palabra, "\\b")
mapa_palabras <- setNames(dic_palabras$Reemplazo, patrones_palabras)

datos_procesados <- datos_procesados %>%
  mutate(
    # Reemplazo de palabras e hiperónimos ("profesor/profesora/profe" -> "docente")
    Comentario_Normalizado = str_replace_all(Texto_Frases_OK, mapa_palabras),
    # Limpieza final de espacios sobrantes
    Comentario_Normalizado = str_trim(str_squish(Comentario_Normalizado))
  ) %>%
  select(-Texto_Base, -Texto_Frases_OK)

# 5. EXPORTACIÓN DE RESULTADOS
if (!dir.exists(dirname(ruta_salida))) dir.create(dirname(ruta_salida), recursive = TRUE)
write_csv2(datos_procesados, ruta_salida)

message("✅ SCRIPT 004B COMPLETADO: Columna 'Comentario_Normalizado' creada y guardada en PARTE 2.")
