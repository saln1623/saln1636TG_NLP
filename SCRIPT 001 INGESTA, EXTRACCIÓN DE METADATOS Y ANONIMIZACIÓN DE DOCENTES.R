# ==============================================================================
# SCRIPT 001: INGESTA, EXTRACCIÓN DE METADATOS Y ANONIMIZACIÓN DE DOCENTES
# ==============================================================================
# Proyecto: Trabajo de Grado - NLP Evaluaciones Docentes
# Autor: Santiago López Narváez
# Descripción: Lee recursivamente las encuestas en Excel, extrae dinámicamente
#              los metadatos (Escuela, Semestre, Materia, Grupo), extrae los 
#              comentarios y asigna un ID anonimizado a docentes (76001M...).
#
# 📥 ENTRADA: 
#    - Archivos .xlsx alojados en:
#      "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/Evaluaciones de asignaturas"
#
# 📤 SALIDA: 
#    - Archivos exportados a:
#      "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/"
#      1. Base_Datos_Evaluaciones_Agrupada.xlsx
#      2. Base_Datos_Evaluaciones_consolidada.xlsx
#      3. Llave_Identificacion_Profesores.xlsx
# ==============================================================================

library(tidyverse)
library(readxl) 
library(writexl)

# ------------------------------------------------------------------------------
# 1. FUNCIÓN GENÉRICA, BLINDADA Y MULTI-HOJA
# ------------------------------------------------------------------------------
procesar_encuestas_facultad <- function(ruta_archivo) {
  
  message(paste("Procesando archivo:", basename(ruta_archivo)))
  
  nombre_archivo <- tolower(basename(ruta_archivo))
  tipo_encuesta_base <- "No definido"
  
  if (str_detect(nombre_archivo, "teorico-practico|teorico-practica")) {
    tipo_encuesta_base <- "Teórica-Práctica"
  } else if (str_detect(nombre_archivo, "practica")) {
    tipo_encuesta_base <- "Práctica"
  } else if (str_detect(nombre_archivo, "teorica")) {
    tipo_encuesta_base <- "Teórica"
  }
  
  nombres_hojas <- tryCatch(excel_sheets(ruta_archivo), error = function(e) {
    message("  ⚠️ No se pudieron leer las hojas de este archivo.")
    return(NULL)
  })
  
  if (is.null(nombres_hojas)) return(NULL)
  
  datos_todas_hojas <- map_df(nombres_hojas, function(hoja) {
    
    df_raw <- tryCatch(read_excel(ruta_archivo, sheet = hoja, col_names = FALSE), 
                       error = function(e) return(NULL))
    
    if (is.null(df_raw) || nrow(df_raw) == 0) return(NULL) 
    
    # --- BÚSQUEDA TIPO "RADAR" ---
    limite_filas <- min(20, nrow(df_raw))
    limite_cols <- ncol(df_raw)
    
    escuela_valor <- "Desconocida"
    semestre_valor <- "Desconocido"
    tipo_encuesta_valor <- tipo_encuesta_base
    codigo_radar <- NA_character_
    grupo_radar <- NA_character_
    
    for (i in 1:limite_filas) {
      for (j in 1:limite_cols) {
        celda <- as.character(df_raw[i, j])
        if (!is.na(celda) && celda != "") {
          if (str_detect(celda, "(?i)Departamento|Escuela|Unidad Acad[ée]mica|Programa")) {
            if (j < limite_cols) {
              posible_escuela <- trimws(as.character(df_raw[i, j + 1]))
              if (!is.na(posible_escuela) && posible_escuela != "" && 
                  !str_detect(posible_escuela, "^[0-9.,]+$") && 
                  !str_detect(posible_escuela, "(?i)Semestre|Fecha|Docente|Asignatura")) {
                if (escuela_valor == "Desconocida") escuela_valor <- posible_escuela
              }
            }
          } else if (str_detect(celda, "(?i)^ESCUELA DE |^DEPARTAMENTO DE |^INSTITUTO DE ")) {
            if (escuela_valor == "Desconocida") escuela_valor <- trimws(celda)
          }
          if (str_detect(celda, "(?i)Semestre Académico:") && j < limite_cols) {
            semestre_valor <- trimws(as.character(df_raw[i, j + 1]))
          }
          if (str_detect(celda, "(?i)Tipo Encuesta:") && j < limite_cols) {
            valor_celda <- trimws(as.character(df_raw[i, j + 1]))
            if (!is.na(valor_celda) && valor_celda != "") tipo_encuesta_valor <- valor_celda
          }
          if (str_detect(celda, "(?i)C[oó]digo.*Asignatura|C[oó]digo.*Materia|^C[oó]digo:$") && j < limite_cols) {
            val_codigo <- trimws(as.character(df_raw[i, j + 1]))
            if (!is.na(val_codigo) && val_codigo != "") codigo_radar <- val_codigo
          }
          if (str_detect(celda, "(?i)^Grupo:$") && j < limite_cols) {
            val_grupo <- trimws(as.character(df_raw[i, j + 1]))
            if (!is.na(val_grupo) && val_grupo != "") grupo_radar <- val_grupo
          }
        }
      }
    }
    
    # --- EXTRACCIÓN DE COMENTARIOS ---
    fila_inicio <- which(str_detect(apply(df_raw, 1, paste, collapse=" "), "(?i)Observaciones"))
    if (length(fila_inicio) == 0) return(NULL) 
    
    df_obs <- df_raw[(fila_inicio[1] + 1):nrow(df_raw), ]
    
    df_limpio <- df_obs %>%
      select(ID = 1, Texto = 2) %>% 
      filter(!is.na(ID) | !is.na(Texto)) %>%
      mutate(
        Es_Profesor = is.na(ID) & !is.na(Texto) & str_detect(Texto, " - "),
        Profesor_Crudo = ifelse(Es_Profesor, Texto, NA)
      ) %>%
      fill(Profesor_Crudo, .direction = "down") %>%
      filter(!Es_Profesor) %>% 
      filter(!is.na(ID) & str_detect(ID, "^[0-9]+$")) %>% 
      mutate(
        Facultad = "Ingeniería",
        Escuela = escuela_valor, 
        Semestre = semestre_valor,
        Tipo_Encuesta = tipo_encuesta_valor,
        Hoja_Excel = hoja,
        
        # LÓGICA "IMÁN"
        Codigo_Extraido = str_extract(Profesor_Crudo, "\\b\\d{4,7}[A-Za-z]?\\b"),
        Grupo_Extraido = str_extract(Profesor_Crudo, "\\b\\d{1,3}\\b$"),
        
        Codigo_Materia = coalesce(Codigo_Extraido, codigo_radar, "Sin Código"),
        Grupo = coalesce(Grupo_Extraido, grupo_radar, "Sin Grupo"),
        
        Texto_Sin_Numeros = str_trim(str_remove_all(Profesor_Crudo, "\\b\\d{4,7}[A-Za-z]?\\b|\\b\\d{1,3}\\b$")),
        Docente = str_trim(str_extract(Texto_Sin_Numeros, "^[^-]+")),
        
        Nombre_Materia = str_trim(str_remove(Texto_Sin_Numeros, fixed(Docente))) %>%
          str_remove_all("^-+|-+$") %>% 
          str_trim(),
        
        Nombre_Materia = ifelse(Nombre_Materia == "", "Materia No Identificada", Nombre_Materia)
      ) %>%
      select(Facultad, Escuela, Semestre, Tipo_Encuesta, Hoja_Excel, Docente, Codigo_Materia, Nombre_Materia, Grupo, Comentario = Texto) %>%
      mutate(across(everything(), as.character))
    
    return(df_limpio)
  })
  
  return(datos_todas_hojas)
}

# ------------------------------------------------------------------------------
# 2. EJECUCIÓN E INGESTA
# ------------------------------------------------------------------------------
ruta_entrada_cruda <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/Evaluaciones de asignaturas"

archivos_lista <- list.files(path = ruta_entrada_cruda, pattern = "\\.xlsx$", full.names = TRUE)

if (length(archivos_lista) == 0) stop("❌ No se encontraron archivos .xlsx en la carpeta de origen.")

base_datos_consolidada <- map_df(archivos_lista, procesar_encuestas_facultad)

# ------------------------------------------------------------------------------
# 3. ANONIMIZACIÓN Y CREACIÓN DEL ID DE PROFESOR
# ------------------------------------------------------------------------------
docentes_unicos <- unique(base_datos_consolidada$Docente)
docentes_unicos <- docentes_unicos[!is.na(docentes_unicos) & docentes_unicos != ""]

mapa_docentes <- tibble(
  Docente = docentes_unicos,
  ID_Profesor = sprintf("76%03dM", 1:length(docentes_unicos))
)

base_datos_consolidada <- base_datos_consolidada %>%
  left_join(mapa_docentes, by = "Docente") %>%
  relocate(ID_Profesor, .before = Docente)

# ------------------------------------------------------------------------------
# 4. AGRUPACIÓN DE COMENTARIOS
# ------------------------------------------------------------------------------
base_datos_agrupada <- base_datos_consolidada %>%
  filter(!is.na(Comentario) & str_trim(Comentario) != "") %>%
  group_by(Facultad, Escuela, Semestre, Hoja_Excel, Tipo_Encuesta, Codigo_Materia, Nombre_Materia, Grupo, ID_Profesor, Docente) %>%
  summarise(Comentarios_Concatenados = paste(Comentario, collapse = " -- "), .groups = "drop")

# ------------------------------------------------------------------------------
# 5. ALMACENAMIENTO DE SALIDAS (Ruta DATOS/PARTE 1)
# ------------------------------------------------------------------------------
ruta_salida_datos <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/"

# Crear la carpeta de salida si no existe por seguridad
if (!dir.exists(ruta_salida_datos)) {
  dir.create(ruta_salida_datos, recursive = TRUE)
}

write_xlsx(base_datos_agrupada, paste0(ruta_salida_datos, "Base_Datos_Evaluaciones_Agrupada.xlsx"))
write_xlsx(base_datos_consolidada, paste0(ruta_salida_datos, "Base_Datos_Evaluaciones_consolidada.xlsx"))
write_xlsx(mapa_docentes, paste0(ruta_salida_datos, "Llave_Identificacion_Profesores.xlsx"))

message("✅ ¡PROCESO COMPLETADO! Archivos guardados correctamente en DATOS/PARTE 1.")
