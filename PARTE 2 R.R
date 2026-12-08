# ==========================================
# PRACTICA CALIFICADA - ANALISIS ESTADISTICO
# Proyecto: Proyecto-Ricarlos
# ==========================================

# 1. Importar los datos
datos <- read.csv("datos/practica.csv")

# 2. Verificar la estructura de los datos
print(datos)
str(datos)

# 3. Validar las columnas requeridas
columnas <- c("id", "horas", "puntaje")

if (!all(columnas %in% names(datos))) {
  stop("Faltan columnas requeridas en la base de datos")
}

# 4. Validar identificadores
if (anyDuplicated(datos$id) > 0) {
  stop("Existen identificadores duplicados")
}

# 5. Validar rangos
if (any(datos$horas < 0, na.rm = TRUE)) {
  stop("Existen horas negativas")
}

if (any(datos$puntaje < 0 | datos$puntaje > 20,
        na.rm = TRUE)) {
  stop("Existen puntajes fuera del rango permitido")
}

# 6. Identificar registros completos
n_recibidos <- nrow(datos)

completos <- complete.cases(
  datos[, c("horas", "puntaje")]
)

datos_analisis <- datos[completos, ]

excluidos <- datos$id[!completos]

n_analizados <- nrow(datos_analisis)

# 7. Calcular estadisticos descriptivos
media_horas <- mean(datos_analisis$horas)
sd_horas <- sd(datos_analisis$horas)

media_puntaje <- mean(datos_analisis$puntaje)
sd_puntaje <- sd(datos_analisis$puntaje)

# 8. Realizar correlacion de Pearson
prueba <- cor.test(
  datos_analisis$horas,
  datos_analisis$puntaje,
  method = "pearson",
  alternative = "two.sided",
  conf.level = 0.95
)

r <- unname(prueba$estimate)
valor_p <- prueba$p.value
ic <- prueba$conf.int

# 9. Mostrar resultados en consola
cat("Registros recibidos:", n_recibidos, "\n")
cat("Registros analizados:", n_analizados, "\n")
cat("Registros excluidos:", excluidos, "\n")

cat("Media de horas:", media_horas, "\n")
cat("Desviacion de horas:", sd_horas, "\n")

cat("Media de puntajes:", media_puntaje, "\n")
cat("Desviacion de puntajes:", sd_puntaje, "\n")

cat("Correlacion de Pearson:", r, "\n")
cat("Valor p:", valor_p, "\n")
cat("Intervalo de confianza:", ic, "\n")

# 10. Crear carpeta de resultados
dir.create("resultados", showWarnings = FALSE)

# 11. Guardar resumen estadistico
resumen <- data.frame(
  registros_recibidos = n_recibidos,
  registros_analizados = n_analizados,
  registros_excluidos = paste(excluidos, collapse = ", "),
  media_horas = media_horas,
  sd_horas = sd_horas,
  media_puntaje = media_puntaje,
  sd_puntaje = sd_puntaje,
  correlacion = r,
  valor_p = valor_p,
  ic_inferior = ic[1],
  ic_superior = ic[2]
)

write.csv(
  resumen,
  "resultados/resumen.csv",
  row.names = FALSE
)

# 12. Generar grafico de dispersion
png("resultados/dispersion.png",
    width = 1000, height = 700)

plot(
  datos_analisis$horas,
  datos_analisis$puntaje,
  main = "Horas de practica y puntaje",
  xlab = "Horas semanales de practica",
  ylab = "Puntaje obtenido",
  pch = 19
)

abline(
  lm(puntaje ~ horas, data = datos_analisis),
  lty = 2
)

dev.off()

# 13. Guardar resultados de la correlacion
salida_correlacion <- c(
  "RESULTADOS DE LA CORRELACION DE PEARSON",
  capture.output(prueba),
  "",
  paste("Registros recibidos:", n_recibidos),
  paste("Registros analizados:", n_analizados),
  paste("Registro excluido:", paste(excluidos, collapse = ", ")),
  paste("Coeficiente r:", r),
  paste("Valor p:", valor_p),
  paste("IC 95%:", paste(ic, collapse = " - "))
)

writeLines(
  salida_correlacion,
  "resultados/correlacion.txt"
)

# 14. Guardar informacion de la sesion
writeLines(
  capture.output(sessionInfo()),
  "resultados/sesion.txt"
)

cat("\nANALISIS COMPLETADO CORRECTAMENTE\n")