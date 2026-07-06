# ======================================================================
# SCRIPT DE INTERPRETACIÓN DE BASE DE DATOS EXTERNA E INFERENCIA (LRPD 02)
# Análisis estadístico de pacientes con lumbalgia
# ======================================================================

# ----------------------------------------------------------------------
# 1. GESTIÓN DE DEPENDENCIAS Y PAQUETES
# ----------------------------------------------------------------------

if (!require(modeest)) {
  install.packages("modeest", dependencies = TRUE)
}

library(modeest)

# ----------------------------------------------------------------------
# 2. IMPORTACIÓN DE LA BASE DE DATOS
# ----------------------------------------------------------------------

# Seleccionar el archivo CSV
expedientes_clinicos <- read.csv(
  file.choose(),
  stringsAsFactors = TRUE,
  encoding = "UTF-8"
)

cat("\n--- ESTRUCTURA DE LA BASE DE DATOS ---\n")
str(expedientes_clinicos)

# ----------------------------------------------------------------------
# 3. ANÁLISIS DESCRIPTIVO DE LA VARIABLE CUALITATIVA
# ----------------------------------------------------------------------

cat("\n--- ANÁLISIS DESCRIPTIVO: VARIABLE CUALITATIVA ---\n")

# Frecuencias
frec_abs_cualitativa <- table(expedientes_clinicos$Tratamiento_Asignado)
frec_rel_cualitativa <- prop.table(frec_abs_cualitativa) * 100

tabla_resumen_cualitativa <- data.frame(
  Frecuencia_Absoluta = as.vector(frec_abs_cualitativa),
  Porcentaje = paste0(round(as.vector(frec_rel_cualitativa), 2), "%")
)

rownames(tabla_resumen_cualitativa) <- names(frec_abs_cualitativa)

print(tabla_resumen_cualitativa)

# Gráfico de barras

barplot(
  frec_abs_cualitativa,
  main = "Distribución de Pacientes según Protocolo Clínico",
  xlab = "Esquema Fisioterapéutico Asignado",
  ylab = "Frecuencia Absoluta",
  col = c("#4F81BD", "#C0504D", "#9BBB59"),
  border = "white",
  ylim = c(0, max(frec_abs_cualitativa) + 10)
)

# ----------------------------------------------------------------------
# 4. ANÁLISIS DESCRIPTIVO DE LA VARIABLE CUANTITATIVA
# ----------------------------------------------------------------------

cat("\n--- ANÁLISIS DESCRIPTIVO: VARIABLE CUANTITATIVA ---\n")

expedientes_clinicos$Sesiones_Asistidas <-
  as.numeric(as.character(expedientes_clinicos$Sesiones_Asistidas))

# Medidas de tendencia central

media_global <- mean(expedientes_clinicos$Sesiones_Asistidas, na.rm = TRUE)
mediana_global <- median(expedientes_clinicos$Sesiones_Asistidas, na.rm = TRUE)
moda_global <- mfv(expedientes_clinicos$Sesiones_Asistidas, na.rm = TRUE)

cat("Media:", round(media_global, 2), "\n")
cat("Mediana:", mediana_global, "\n")
cat("Moda:", paste(moda_global, collapse = ", "), "\n")

# Medidas de dispersión

desviacion_global <- sd(expedientes_clinicos$Sesiones_Asistidas, na.rm = TRUE)

limites_rango <- range(expedientes_clinicos$Sesiones_Asistidas, na.rm = TRUE)

amplitud_rango <- limites_rango[2] - limites_rango[1]

cat("Desviación estándar:", round(desviacion_global, 2), "\n")
cat("Rango:", amplitud_rango, "\n")

# Histograma

hist(
  expedientes_clinicos$Sesiones_Asistidas,
  main = "Histograma: Distribución de Sesiones",
  xlab = "Número de sesiones",
  ylab = "Frecuencia",
  col = "#555555",
  border = "white",
  breaks = 6,
  labels = TRUE
)

# ----------------------------------------------------------------------
# 5. ANÁLISIS INFERENCIAL (ANOVA)
# ----------------------------------------------------------------------

cat("\n--- ANÁLISIS DE VARIANZA (ANOVA) ---\n")

modelo_anova_lumbalgia <-
  aov(
    Sesiones_Asistidas ~ Tratamiento_Asignado,
    data = expedientes_clinicos
  )

resumen_anova <- summary(modelo_anova_lumbalgia)

print(resumen_anova)

# ----------------------------------------------------------------------
# 6. COMPARACIONES MÚLTIPLES (TUKEY)
# ----------------------------------------------------------------------

cat("\n--- PRUEBA POST-HOC DE TUKEY ---\n")

analisis_tukey <- TukeyHSD(modelo_anova_lumbalgia)

print(analisis_tukey)
expedientes_clinicos <- read.csv(
  file.choose(),
  stringsAsFactors = TRUE,
  encoding = "UTF-8"
)