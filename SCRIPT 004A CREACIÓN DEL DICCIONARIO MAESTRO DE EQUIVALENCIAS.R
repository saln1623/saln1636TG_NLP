# ==============================================================================
# SCRIPT 004A: CREACIÓN DEL DICCIONARIO MAESTRO DE EQUIVALENCIAS
# Autor: Santiago (Trabajo de Grado)
# Propósito: Generar el archivo Excel con reglas de normalización basadas en el corpus
# ==============================================================================

library(writexl)
library(dplyr)

message("Construyendo el diccionario de equivalencias con los términos del corpus...")

# 1. DICCIONARIO DE FRASES (Agrupación de N-gramas compuestos)
# Conecta conceptos de varias palabras con guion bajo para convertirlos en un solo token.
dic_frases <- data.frame(
  Expresion = c(
    # Dominio y conocimiento
    "dominio del tema", "dominio de tema", "dominio tema", 
    "gran dominio", "amplio dominio", "amplio conocimiento", "sabe mucho",
    # Contexto práctico y laboral
    "vida laboral", "mundo laboral", "vida real", "mundo real", "casos reales", "vida profesional", "entorno laboral",
    # Infraestructura y herramientas
    "campus virtual", "correo electronico", "correo institucional", "clases virtuales",
    # Evaluaciones y academia
    "proyecto final", "trabajo final", "primer parcial", "segundo parcial", "nota final", "carga academica",
    # Oportunidades de mejora
    "podria mejorar", "puede mejorar", "debe mejorar", "deberia mejorar", "hace falta", "falta mejorar",
    # Jerga y modismos
    "muy bien", "super bien", "demasiado bien", "bastante bien"
  ),
  Reemplazo = c(
    # Dominio
    "dominio_tema", "dominio_tema", "dominio_tema", 
    "dominio_tema", "dominio_tema", "dominio_tema", "dominio_tema",
    # Contexto
    "contexto_laboral", "contexto_laboral", "contexto_laboral", "contexto_laboral", "contexto_laboral", "contexto_laboral", "contexto_laboral",
    # Infraestructura
    "campus_virtual", "correo_electronico", "correo_electronico", "clase_virtual",
    # Evaluaciones
    "proyecto_final", "proyecto_final", "evaluacion", "evaluacion", "calificacion", "carga_academica",
    # Mejora
    "oportunidad_mejora", "oportunidad_mejora", "oportunidad_mejora", "oportunidad_mejora", "oportunidad_mejora", "oportunidad_mejora",
    # Jerga
    "excelente", "excelente", "excelente", "bueno"
  ),
  stringsAsFactors = FALSE
)

# 2. DICCIONARIO DE PALABRAS (Unificación de género, plurales y sinónimos)
# Colapsa las variaciones en un solo término estándar.
dic_palabras <- data.frame(
  Palabra = c(
    # Roles
    "profesor", "profesora", "profesores", "profesoras", 
    "profe", "profes", "maestro", "maestra", "docentes", "teacher",
    # Adjetivos positivos (normalización a masculino singular)
    "buena", "buenos", "buenas", "gran", "mejores", "mejor",
    "excelentes", "exelente", "exelentes", 
    "chevere", "bacano", "chimba",
    # Adjetivos negativos
    "pesimo", "pesima", "malos", "malas", "aburrida", "aburridor", "aburrido",
    # Conceptos académicos
    "materias", "asignatura", "asignaturas", 
    "cursos", "clases", 
    "metodologias", "pedagogias", "pedagogia", "didacticas", "didactica",
    "parciales", "quiz", "quices", "examenes", "examen"
  ),
  Reemplazo = c(
    # Roles
    "docente", "docente", "docente", "docente", 
    "docente", "docente", "docente", "docente", "docente", "docente",
    # Adjetivos
    "buen", "buen", "buen", "buen", "buen", "buen",
    "excelente", "excelente", "excelente",
    "agradable", "agradable", "excelente",
    # Negativos
    "malo", "malo", "malo", "malo", "malo", "malo", "malo",
    # Académicos
    "materia", "materia", "materia",
    "curso", "clase",
    "metodologia", "metodologia", "metodologia", "metodologia", "metodologia",
    "evaluacion", "evaluacion", "evaluacion", "evaluacion", "evaluacion"
  ),
  stringsAsFactors = FALSE
)

# 3. EXPORTACIÓN DEL EXCEL
ruta_diccionario <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/NLP DATOS/diccionario_equivalencias.xlsx"
if (!dir.exists(dirname(ruta_diccionario))) dir.create(dirname(ruta_diccionario), recursive = TRUE)

hojas_excel <- list(
  "Diccionario_Frases" = dic_frases,
  "Diccionario_Palabras" = dic_palabras
)

write_xlsx(hojas_excel, path = ruta_diccionario)

message("✅ SCRIPT 004A COMPLETADO: Diccionario maestro creado exitosamente.")
message(paste("📍 Revisa el archivo en:", ruta_diccionario))