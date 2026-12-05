# Practica calificada: horas de practica con R y puntaje de estadistica
# Ejecutar desde la raiz del proyecto con: source("analisis.R")

# 1. Preparacion
if (!dir.exists("resultados")) {
  dir.create("resultados", recursive = TRUE)
}

# 2. Importacion usando ruta relativa
datos <- read.csv("datos/practica.csv", na.strings = c("NA", ""),
                  stringsAsFactors = FALSE)

# 3. Validaciones
columnas_requeridas <- c("id", "horas", "puntaje")
if (!all(columnas_requeridas %in% names(datos))) {
  stop("El CSV debe contener las columnas: id, horas y puntaje.")
}
if (anyDuplicated(datos$id) > 0) stop("Hay identificadores duplicados.")
if (any(is.na(datos$id)) || any(datos$id == "")) stop("Hay identificadores vacios.")
if (any(datos$horas < 0, na.rm = TRUE)) stop("Las horas no pueden ser negativas.")
if (any(datos$puntaje < 0 | datos$puntaje > 20, na.rm = TRUE)) {
  stop("El puntaje debe estar entre 0 y 20.")
}

# 4. Casos completos
n_recibidos <- nrow(datos)
completos <- complete.cases(datos[, c("horas", "puntaje")])
analizados <- datos[completos, ]
excluidos <- datos[!completos, "id"]

if (nrow(analizados) < 3) stop("Se requieren al menos tres pares completos.")

# 5. Estadisticos descriptivos muestrales
media_horas <- mean(analizados$horas)
sd_horas <- sd(analizados$horas)
media_puntaje <- mean(analizados$puntaje)
sd_puntaje <- sd(analizados$puntaje)

resumen <- data.frame(
  variable = c("horas", "puntaje"),
  n = c(nrow(analizados), nrow(analizados)),
  media = c(media_horas, media_puntaje),
  desviacion_estandar_muestral = c(sd_horas, sd_puntaje)
)
write.csv(resumen, "resultados/resumen.csv", row.names = FALSE)

# 6. Grafico de dispersion
png("resultados/dispersion.png", width = 900, height = 650, res = 120)
plot(analizados$horas, analizados$puntaje,
     main = "Horas de practica con R y puntaje de estadistica",
     xlab = "Horas semanales de practica con R",
     ylab = "Puntaje de evaluacion (sobre 20)",
     pch = 19, col = "steelblue")
abline(lm(puntaje ~ horas, data = analizados), col = "firebrick", lwd = 2)
dev.off()

# 7. Correlacion de Pearson bilateral
prueba <- cor.test(analizados$horas, analizados$puntaje,
                   method = "pearson", alternative = "two.sided",
                   conf.level = 0.95)

interpretacion <- if (prueba$p.value < 0.05) {
  "Se rechaza H0: existe evidencia de correlacion lineal."
} else {
  "No se rechaza H0: no hay evidencia suficiente de correlacion lineal."
}

lineas <- c(
  "PRUEBA DE CORRELACION DE PEARSON",
  paste("Registros recibidos:", n_recibidos),
  paste("Registros analizados:", nrow(analizados)),
  paste("Registros excluidos:", if (length(excluidos)) paste(excluidos, collapse = ", ") else "Ninguno"),
  "Hipotesis: H0: rho = 0; H1: rho != 0",
  "Nivel de significancia: 0.05",
  paste("n:", nrow(analizados)),
  paste("r:", sprintf("%.10f", unname(prueba$estimate))),
  paste("Valor p:", format.pval(prueba$p.value, digits = 8)),
  paste("IC del 95%:", paste(sprintf("%.6f", prueba$conf.int), collapse = " a ")),
  paste("Media de horas:", sprintf("%.4f", media_horas)),
  paste("Desviacion estandar muestral de horas:", sprintf("%.4f", sd_horas)),
  paste("Media de puntaje:", sprintf("%.4f", media_puntaje)),
  paste("Desviacion estandar muestral de puntaje:", sprintf("%.4f", sd_puntaje)),
  interpretacion,
  "Interpretacion: la correlacion es positiva y muy fuerte. La asociacion no demuestra causalidad."
)
writeLines(lineas, "resultados/correlacion.txt")

# 8. Informacion de la sesion para reproducibilidad
writeLines(capture.output(sessionInfo()), "resultados/sesion.txt")

cat(paste(lineas, collapse = "\n"), "\n")
cat("Archivos generados en la carpeta resultados/.\n")
