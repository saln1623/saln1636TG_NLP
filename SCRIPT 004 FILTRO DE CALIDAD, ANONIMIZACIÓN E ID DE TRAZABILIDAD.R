# ==============================================================================
# SCRIPT 004: FILTRO DE CALIDAD, ANONIMIZACIÓN E ID DE TRAZABILIDAD
# ==============================================================================
# Proyecto: Trabajo de Grado - NLP Evaluaciones Docentes
# Autor: Santiago López Narváez
# Descripción: Integra la lógica de depuración de ruido (5.3) y la remoción 
#              de nombres propios con creación de ID_Comentario único (5.5).
#
# 📥 ENTRADAS: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Llave_Identificacion_Profesores.xlsx"
#
# 📤 SALIDA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_anonimizados_utiles.csv"
# ==============================================================================

library(tidyverse)
library(readxl)
library(writexl)
library(readr)
library(knitr)

# ------------------------------------------------------------------------------
# 1. CARGA DE DATOS
# ------------------------------------------------------------------------------
ruta_base <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"
ruta_llave <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Llave_Identificacion_Profesores.xlsx"

datos_brutos <- read_excel(ruta_base)
llave_profes <- read_excel(ruta_llave)

# ------------------------------------------------------------------------------
# 2. FILTRO DE CALIDAD DEFINITIVO (LÓGICA DEL SCRIPT 5.3)
# ------------------------------------------------------------------------------
datos_calidad <- datos_brutos %>%
  mutate(
    Semestre = factor(Semestre, levels = c("Primer semestre de 2024", 
                                           "Segundo semestre de 2024", 
                                           "Primer semestre de 2025"))
  ) %>%
  filter(!is.na(Semestre)) %>%
  mutate(
    Texto_Base = tolower(as.character(Comentario)),
    Texto_Base = chartr("áéíóúüñ", "aeiouun", Texto_Base),
    Comentario_Plano = str_replace_all(Texto_Base, "[^a-z0-9\\s]", ""),
    Comentario_Plano = str_trim(str_squish(Comentario_Plano)),
    Cantidad_Letras = str_count(Texto_Base, "[a-z]"),
    Cantidad_Palabras = str_count(Comentario_Plano, "\\w+"),
    Longitud_Char = nchar(Comentario_Plano)
  ) %>%
  mutate(
    Tipo_Comentario = case_when(
      is.na(Comentario) | Comentario_Plano == "" | Comentario_Plano == "na" ~ "Sin registro",
      Cantidad_Letras == 0 ~ "Ruido (Sin texto real)",
      Comentario_Plano %in% c("ninguna", "nada", "no aplica", "sin observaciones", 
                              "ninguno", "enviado", "ok", "sin comentarios", 
                              "no hay", "no hay observacion", "no", "5mentarios", "hola", 
                              "espero", "mm", "n a") ~ "Ruido (Palabras vacías)",
      grepl("(ningun|nada|no aplica|no tengo|sin observaci|enviado)", Comentario_Plano) & Cantidad_Palabras <= 4 ~ "Ruido (Palabras vacías)",
      Longitud_Char < 3 ~ "Ruido (Muy corto)",
      TRUE ~ "Comentario Útil"
    )
  )

# ------------------------------------------------------------------------------
# 3. DICCIONARIO DE NOMBRES Y ANONIMIZACIÓN (LÓGICA DEL SCRIPT 5.5)
# ------------------------------------------------------------------------------
palabras_nombres <- llave_profes$Docente %>%
  tolower() %>%
  chartr("áéíóúüñ", "aeiouun", .) %>%
  str_split("\\s+") %>%
  unlist() %>%
  unique()

palabras_nombres <- palabras_nombres[nchar(palabras_nombres) > 2]
patron_nombres <- paste0("\\b(", paste(palabras_nombres, collapse = "|"), ")\\b")

# ------------------------------------------------------------------------------
# 4. DEPURACIÓN, CREACIÓN DE ID_COMENTARIO Y EXPORTACIÓN
# ------------------------------------------------------------------------------
datos_utiles_finales <- datos_calidad %>%
  filter(Tipo_Comentario == "Comentario Útil") %>%
  mutate(
    Comentario_Anonimizado = str_replace_all(Comentario_Plano, patron_nombres, ""),
    Comentario_Anonimizado = str_squish(Comentario_Anonimizado),
    Semestre_Limpio = str_replace_all(as.character(Semestre), "\\s+", ""),
    Num_Consecutivo = row_number(),
    ID_Comentario = paste(Semestre_Limpio, Codigo_Materia, ID_Profesor, Grupo, Num_Consecutivo, sep = "_")
  ) %>%
  select(ID_Comentario, everything(), -Semestre_Limpio, -Num_Consecutivo)

# Exportación a PARTE 2
ruta_salida <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_anonimizados_utiles.csv"
if (!dir.exists(dirname(ruta_salida))) dir.create(dirname(ruta_salida), recursive = TRUE)
write_excel_csv2(datos_utiles_finales, file = ruta_salida)

message("✅ SCRIPT 004 COMPLETADO: Datos filtrados, anonimizados y guardados en PARTE 2.")
