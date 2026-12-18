# ==============================================================================
# SCRIPT 007V4 (MUESTREO): EXTRACCIÓN DE MUESTRA ALEATORIA ESTRATIFICADA CIEGA
# Autor: Santiago López Narváez (Trabajo de Grado)
# Propósito: Extraer n = 60 comentarios (n_h = 15 por estrato de sentimiento),
#            permutar aleatoriamente las filas y exportar:
#              1) Planilla ciega para revisores (SIN columna Categoria_Sentimiento
#                 ni puntajes internos del algoritmo).
#              2) Llave oculta de verificación para el cálculo de concordancia.
# ==============================================================================

library(tidyverse)

# ------------------------------------------------------------------------------
# 1. Definir las rutas (unificadas en PARTE 3)
# ------------------------------------------------------------------------------
ruta_parte3 <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 3"
if (!dir.exists(ruta_parte3)) dir.create(ruta_parte3, recursive = TRUE)

ruta_entrada      <- file.path(ruta_parte3, "datos_sentimientos_final.csv")
ruta_salida_ciega <- file.path(ruta_parte3, "muestra_revision_manual_1_ciega.csv")
ruta_salida_llave <- file.path(ruta_parte3, "muestra_revision_manual_1_llave.csv")

# ------------------------------------------------------------------------------
# 2. Verificar que exista el archivo de entrada
# ------------------------------------------------------------------------------
if (!file.exists(ruta_entrada)) {
  stop("No se encontró el archivo de entrada: ", ruta_entrada)
}

# ------------------------------------------------------------------------------
# 3. Leer datos clasificados y verificar columnas y tamaños de estrato
# ------------------------------------------------------------------------------
datos_clasificados <- read.csv2(
  ruta_entrada,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

columnas_necesarias <- c(
  "ID_Comentario",
  "Comentario_Normalizado",
  "Puntaje_Neto",
  "N_Quejas",
  "Tiene_Contraste",
  "Categoria_Sentimiento"
)

columnas_faltantes <- setdiff(columnas_necesarias, names(datos_clasificados))
if (length(columnas_faltantes) > 0) {
  stop("Faltan columnas en el archivo de entrada: ", paste(columnas_faltantes, collapse = ", "))
}

conteo_categorias <- datos_clasificados %>%
  count(Categoria_Sentimiento, name = "cantidad")

if (any(conteo_categorias$cantidad < 15)) {
  print(conteo_categorias)
  stop("Una o más categorías tienen menos de 15 observaciones.")
}

# ------------------------------------------------------------------------------
# 4. Generar muestra estratificada (n_h = 15 por estrato; n = 60) y mezclar filas
# ------------------------------------------------------------------------------
set.seed(124)
muestra_revision_1 <- datos_clasificados %>%
  group_by(Categoria_Sentimiento) %>%
  slice_sample(n = 15) %>%
  ungroup() %>%
  select(
    ID_Comentario,
    Comentario_Normalizado,
    Puntaje_Neto,
    N_Quejas,
    Tiene_Contraste,
    Categoria_Sentimiento
  )

set.seed(901)
muestra_revision_1_mezclada <- muestra_revision_1 %>%
  slice_sample(prop = 1)

# ------------------------------------------------------------------------------
# 5. Separar llave oculta y planilla CIEGA (removiendo la categoría del algoritmo)
# ------------------------------------------------------------------------------
llave_oculta <- muestra_revision_1_mezclada

planilla_ciega <- muestra_revision_1_mezclada %>%
  select(ID_Comentario, Comentario_Normalizado) %>%
  mutate(Evaluacion_Humana = "")

write.csv2(llave_oculta, file = ruta_salida_llave, row.names = FALSE)
write.csv2(planilla_ciega, file = ruta_salida_ciega, row.names = FALSE)

message("✅ Proceso de muestreo estratificado ciego completado.")
message("Planilla ciega (enviar a evaluadores): ", ruta_salida_ciega)
message("Llave oculta (resguardar por separado): ", ruta_salida_llave)
message("Número de filas: ", nrow(planilla_ciega))
