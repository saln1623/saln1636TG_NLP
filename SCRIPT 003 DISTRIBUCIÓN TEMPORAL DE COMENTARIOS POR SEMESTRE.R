# ==============================================================================
# SCRIPT 003: DISTRIBUCIÓN TEMPORAL DE COMENTARIOS POR SEMESTRE
# ==============================================================================
# Proyecto: Trabajo de Grado - NLP Evaluaciones Docentes
# Autor: Santiago López Narváez
# Descripción: Carga la base consolidada, calcula el volumen de comentarios por 
#              período académico, fuerza el ordenamiento cronológico de los 
#              semestres y exporta la figura representativa para el documento.
#
# 📥 ENTRADA: 
#    - "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"
#
# 📤 SALIDAS: 
#    - "Figura_Distribucion_Comentarios.png" (Guardado en alta resolución, 300 DPI)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. LIBRERÍAS REQUERIDAS
# ------------------------------------------------------------------------------
library(tidyverse)
library(readxl)

# ------------------------------------------------------------------------------
# 2. CARGA DE DATOS Y CONTEO CRONOLÓGICO
# ------------------------------------------------------------------------------
ruta_entrada <- "C:/Users/hp/Documents/A Semesters/TRABAJO DE GRADO/DATOS/PARTE 1/Base_Datos_Evaluaciones_consolidada.xlsx"

message("Cargando base de datos para análisis temporal...")
base_datos_consolidada <- read_excel(ruta_entrada)

# Conteo y ordenamiento de la variable 'Semestre'
conteo_semestres <- base_datos_consolidada %>%
  filter(!is.na(Comentario) & str_trim(Comentario) != "") %>%
  group_by(Semestre) %>%  
  summarise(Total_Comentarios = n(), .groups = "drop") %>%
  mutate(Semestre = factor(Semestre, levels = c("Primer semestre de 2024", 
                                                "Segundo semestre de 2024", 
                                                "Primer semestre de 2025")))

# Verificación en consola
print("Distribución de comentarios por semestre:")
print(conteo_semestres)

# ------------------------------------------------------------------------------
# 3. GENERACIÓN DEL GRÁFICO DE BARRAS
# ------------------------------------------------------------------------------
grafico_distribucion <- ggplot(conteo_semestres, aes(x = Semestre, y = Total_Comentarios, fill = Semestre)) +
  geom_col(color = "black", alpha = 0.85, width = 0.6) + 
  geom_text(aes(label = Total_Comentarios), vjust = -0.5, size = 5, fontface = "bold", color = "#2c3e50") +
  scale_fill_brewer(palette = "Blues") +
  labs(
    title = "Comentarios en Evaluaciones Docentes - Facultad de Ingeniería",
    subtitle = "Distribución por Período Académico",
    x = "Período Académico",
    y = "Cantidad de Comentarios"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
    axis.title = element_text(face = "bold", size = 11),
    axis.text = element_text(size = 11),
    legend.position = "none", 
    panel.grid.major.x = element_blank() 
  )

# Mostrar en el entorno gráfico de RStudio
print(grafico_distribucion)

# ------------------------------------------------------------------------------
# 4. EXPORTACIÓN DE LA FIGURA
# ------------------------------------------------------------------------------
ggsave("Figura_Distribucion_Comentarios.png", plot = grafico_distribucion, width = 8, height = 5, dpi = 300)

message("✅ SCRIPT COMPLETADO. Imagen 'Figura_Distribucion_Comentarios.png' exportada con éxito.")

