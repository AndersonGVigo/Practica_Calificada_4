# PRACTICA CALIFICADA 4
# Sistematizacion y Metodos Estadisticos
# Correlacion de Pearson

# 1. Importacion de datos
datos <- read.csv("datos/practica.csv")

# 2. Validacion de datos
stopifnot(
  identical(names(datos), c("id", "horas", "puntaje")),
  !anyNA(datos$id),
  all(nzchar(trimws(datos$id))),
  anyDuplicated(datos$id) == 0,
  is.numeric(datos$horas),
  is.numeric(datos$puntaje),
  all(is.finite(datos$horas[!is.na(datos$horas)])),
  all(datos$horas >= 0, na.rm = TRUE),
  all(datos$puntaje >= 0 &
        datos$puntaje <= 20, na.rm = TRUE)
)

# 3. Manejo de valores faltantes
completos <- complete.cases(datos[, c("horas", "puntaje")])
datos_limpios <- datos[completos, ]
excluidos <- datos$id[!completos]

cat("Registros recibidos:", nrow(datos), "\n")
cat("Registros analizados:", nrow(datos_limpios), "\n")
cat("Registros excluidos:", excluidos, "\n")

# 4. Estadistica descriptiva
resumen <- data.frame(
  variable = c("Horas", "Puntaje"),
  n = nrow(datos_limpios),
  media = c(
    mean(datos_limpios$horas),
    mean(datos_limpios$puntaje)
  ),
  desviacion_estandar = c(
    sd(datos_limpios$horas),
    sd(datos_limpios$puntaje)
  )
)

print(resumen)

# 5. Crear carpeta de resultados
dir.create("resultados", showWarnings = FALSE)

write.csv(
  resumen,
  "resultados/resumen.csv",
  row.names = FALSE
)

# 6. Grafico de dispersion
png(
  "resultados/dispersion.png",
  width = 1600,
  height = 1200,
  res = 180
)

plot(
  datos_limpios$horas,
  datos_limpios$puntaje,
  main = "Horas de practica y puntaje obtenido",
  xlab = "Horas semanales de practica con R",
  ylab = "Puntaje de evaluacion (0-20)",
  pch = 19,
  col = "steelblue",
  ylim = c(0, 20)
)

abline(
  lm(puntaje ~ horas, data = datos_limpios),
  col = "red",
  lwd = 2
)

dev.off()

# 7. Correlacion de Pearson bilateral
correlacion <- cor.test(
  datos_limpios$horas,
  datos_limpios$puntaje,
  method = "pearson",
  alternative = "two.sided",
  conf.level = 0.95
)

print(correlacion)

# 8. Guardar resultados de correlacion
capture.output({
  cat("CORRELACION DE PEARSON\n")
  cat("Registros recibidos:", nrow(datos), "\n")
  cat("Registros analizados:", nrow(datos_limpios), "\n")
  cat("Registros excluidos:", excluidos, "\n")
  cat("Nivel de significancia: 0.05\n\n")
  
  print(correlacion)
  
  if (correlacion$p.value < 0.05) {
    cat("\nDecision: Se rechaza la hipotesis nula.\n")
  } else {
    cat("\nDecision: No se rechaza la hipotesis nula.\n")
  }
}, file = "resultados/correlacion.txt")

# 9. Informacion de la sesion
capture.output(
  sessionInfo(),
  file = "resultados/sesion.txt"
)

cat("\nAnalisis finalizado correctamente.\n")
