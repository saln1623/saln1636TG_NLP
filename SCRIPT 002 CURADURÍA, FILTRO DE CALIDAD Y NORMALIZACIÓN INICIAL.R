# ==============================================================================
# SCRIPT 002: CURADURÍA, FILTRO DE CALIDAD Y NORMALIZACIÓN INICIAL
# ==============================================================================
# Proyecto: Trabajo de Grado - NLP Evaluaciones Docentes
# Autor: Santiago López Narváez
# Descripción: Lee la base consolidada, aplica normalización de caracteres 
#              (remoción de tildes y símbolos), evalúa heurísticas de ruido 
#              (muletillas, vacíos, basura técnica) y exporta el corpus 
#              depurado para NLP.
#
# 📥 ENTRADA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"
#
# 📤 SALIDA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2/datos_nlp_procesados.csv"
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. LIBRERÍAS
# ------------------------------------------------------------------------------
library(tidyverse)
library(readxl)
library(readr)
library(knitr)

# ------------------------------------------------------------------------------
# 2. CARGA DE DATOS Y ORDENAMIENTO
# ------------------------------------------------------------------------------
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"

message("Cargando base de datos consolidada...")
datos_brutos <- read_excel(ruta_entrada)

datos_brutos <- datos_brutos %>%
  mutate(Semestre = factor(Semestre, 
                           levels = c("Primer semestre de 2024", 
                                      "Segundo semestre de 2024", 
                                      "Primer semestre de 2025"))) %>%
  filter(!is.na(Semestre))

# ------------------------------------------------------------------------------
# 3. FILTRO DE CALIDAD DEL TEXTO (ALGORITMO MEJORADO 5.1)
# ------------------------------------------------------------------------------
message("Evaluando reglas de calidad y depuración de ruido...")

datos_calidad <- datos_brutos %>%
  mutate(
    # Normalización: minúsculas y eliminación de tildes
    Texto_Base = tolower(as.character(Comentario)),
    Texto_Base = chartr("áéíóúüñ", "aeiouun", Texto_Base),
    
    # Limpieza de símbolos (mantiene solo letras, números y espacios)
    Comentario_Plano = str_replace_all(Texto_Base, "[^a-z0-9\\s]", ""),
    Comentario_Plano = str_trim(str_squish(Comentario_Plano)),
    
    # Métricas de conteo
    Cantidad_Letras = str_count(Texto_Base, "[a-z]"),
    Cantidad_Palabras = str_count(Comentario_Plano, "\\w+"),
    Longitud_Char = nchar(Comentario_Plano)
  ) %>%
  mutate(
    Tipo_Comentario = case_when(
      # R1: Sin registro o vacíos tras remover símbolos
      is.na(Comentario) | Comentario_Plano == "" | Comentario_Plano == "na" ~ "Sin registro",
      
      # R2: Basura técnica (sin letras reales)
      Cantidad_Letras == 0 ~ "Ruido (Sin texto real)",
      
      # R3A: Frases exactas de descarte
      Comentario_Plano %in% c("ninguna", "nada", "no aplica", "sin observaciones", 
                              "ninguno", "enviado", "ok", "sin comentarios", 
                              "no hay", "no hay observacion", "no", "5mentarios", "hola", 
                              "espero", "mm", "n a") ~ "Ruido (Palabras vacías)",
      
      # R3B: Patrones de vacío en respuestas cortas
      grepl("(ningun|nada|no aplica|no tengo|sin observaci|enviado)", Comentario_Plano) & Cantidad_Palabras <= 4 ~ "Ruido (Palabras vacías)",
      
      # R4: Longitud extremadamente corta
      Longitud_Char < 3 ~ "Ruido (Muy corto)",
      
      # Todo lo demás (incluye "todo bien", "excelente", etc.) es ÚTIL
      TRUE ~ "Comentario Útil"
    )
  )

# Reporte de Calidad en Consola
tabla_ruido <- datos_calidad %>%
  count(Tipo_Comentario, name = "Cantidad") %>%
  mutate(Porcentaje = paste0(round((Cantidad / sum(Cantidad)) * 100, 1), "%")) %>%
  arrange(desc(Cantidad))

print(kable(tabla_ruido, format = "simple", caption = "Reporte General de Calidad de Texto"))

# ------------------------------------------------------------------------------
# 4. EXPORTACIÓN DEL CORPUS DEPURADO (PARTE 2)
# ------------------------------------------------------------------------------
datos_nlp <- datos_calidad %>%
  filter(Tipo_Comentario == "Comentario Útil")

dir_salida_parte2 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 2"
if (!dir.exists(dir_salida_parte2)) dir.create(dir_salida_parte2, recursive = TRUE)

# Exportación directa
write_excel_csv2(
  datos_nlp, 
  file = file.path(dir_salida_parte2, "datos_nlp_procesados.csv")
)

message(paste("✅ PROCESO COMPLETADO. Corpus filtrado con", nrow(datos_nlp), "comentarios útiles guardado en DATOS/PARTE 2."))

