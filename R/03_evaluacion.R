# PASO 1: Verificar que los objetos necesarios estén disponibles

objetos_necesarios <- c(
  "modelo_lineal_final",
  "modelo_arbol_final",
  "prueba_modelo"
)

objetos_faltantes <- objetos_necesarios[
  !vapply(objetos_necesarios, exists, logical(1), inherits = TRUE)
]

if (length(objetos_faltantes) > 0) {
  stop(
    paste(
      "Faltan los siguientes objetos:",
      paste(objetos_faltantes, collapse = ", "),
      ". Ejecuta primero R/01_eda.R, R/02_modelado.R y R/04_arbol_de_regresion.R."
    ),
    call. = FALSE
  )
}

if (nrow(prueba_modelo) == 0) {
  stop("El conjunto de prueba está vacío.", call. = FALSE)
}


# PASO 2: Generar las predicciones de los tres métodos

# 1. Predicciones de la regresión lineal

prediccion_lineal <- predict(
  modelo_lineal_final,
  newdata = prueba_modelo
)

# 2. Predicciones del árbol de regresión

prediccion_arbol <- predict(
  modelo_arbol_final,
  newdata = prueba_modelo
)

# 3. Método de referencia: ventas reales del mes anterior

prediccion_referencia <- prueba_modelo$unidades_mes_anterior

# Recuperar las unidades reales del conjunto de prueba

unidades_reales <- prueba_modelo$unidades


# PASO 3: Construir la tabla de evaluación mensual

evaluacion_mensual <- data.frame(
  mes = prueba_modelo$mes,
  real = unidades_reales,
  prediccion_lineal = as.numeric(prediccion_lineal),
  prediccion_arbol = as.numeric(prediccion_arbol),
  prediccion_referencia = prediccion_referencia
)

# Calcular los errores individuales de cada método

evaluacion_mensual$error_lineal <-
  evaluacion_mensual$real - evaluacion_mensual$prediccion_lineal

evaluacion_mensual$error_arbol <-
  evaluacion_mensual$real - evaluacion_mensual$prediccion_arbol

evaluacion_mensual$error_referencia <-
  evaluacion_mensual$real - evaluacion_mensual$prediccion_referencia

# Preparar la tabla específica de predicciones del árbol para el informe

evaluacion_arbol_mensual <- data.frame(
  mes = evaluacion_mensual$mes,
  real = evaluacion_mensual$real,
  prediccion_arbol = evaluacion_mensual$prediccion_arbol,
  error_arbol = evaluacion_mensual$error_arbol
)

# Presentar las predicciones y los errores redondeados

tabla_evaluacion <- transform(
  evaluacion_mensual,
  prediccion_lineal = round(prediccion_lineal, 2),
  prediccion_arbol = round(prediccion_arbol, 2),
  prediccion_referencia = round(prediccion_referencia, 2),
  error_lineal = round(error_lineal, 2),
  error_arbol = round(error_arbol, 2),
  error_referencia = round(error_referencia, 2)
)

cat("\n--- PREDICCIONES Y ERRORES POR MES ---\n")

print(tabla_evaluacion, row.names = FALSE)



# PASO 4: Definir la función para calcular las métricas de evaluación

calcular_metricas <- function(real, pronosticado) {
  
  if (length(real) != length(pronosticado) ||
      length(real) == 0 ||
      anyNA(real) ||
      anyNA(pronosticado) ||
      any(!is.finite(real)) ||
      any(!is.finite(pronosticado))) {
    stop("Los valores reales y pronosticados deben ser válidos y tener la misma longitud.")
  }
  
  errores <- real - pronosticado
  
  ecm <- mean(errores^2)
  
  c(
    MAE = mean(abs(errores)),
    ECM = ecm,
    RMSE = sqrt(ecm),
    R2 = 1 - sum(errores^2) /
      sum((real - mean(real))^2)
  )
}


# PASO 5: Calcular las métricas de los tres métodos

metricas_prueba <- rbind(
  
  regresion_lineal = calcular_metricas(
    unidades_reales,
    prediccion_lineal
  ),
  
  arbol_regresion = calcular_metricas(
    unidades_reales,
    prediccion_arbol
  ),
  
  referencia_mes_anterior = calcular_metricas(
    unidades_reales,
    prediccion_referencia
  )
)

cat("\n--- COMPARACIÓN FINAL DE MODELOS EN TEST ---\n")

comparacion_final <- round(metricas_prueba, 2)

print(comparacion_final)


# PASO 6: Identificar el mejor modelo supervisado según MAE

modelos_supervisados <- metricas_prueba[
  c("regresion_lineal", "arbol_regresion"),
  ,
  drop = FALSE
]

mejor_modelo <- rownames(modelos_supervisados)[
  which.min(modelos_supervisados[, "MAE"])
]

cat("\nMEJOR MODELO SUPERVISADO:", mejor_modelo, "\n")


# PASO 7: Identificar el mejor método general

mejor_metodo_general <- rownames(metricas_prueba)[
  which.min(metricas_prueba[, "MAE"])
]

cat("\nMEJOR MÉTODO GENERAL SEGÚN MAE:", mejor_metodo_general, "\n")


# PASO 8: Interpretación de los resultados

cat("\n--- INTERPRETACIÓN DE LA EVALUACIÓN ---\n")

cat(
  "El mejor modelo supervisado se selecciona según el menor MAE.\n"
)

cat(
  "La referencia utiliza las ventas reales del mes inmediatamente anterior.\n"
)

cat(
  "Un R2 negativo indica que el método evaluado tuvo un rendimiento ",
  "inferior al predictor constante basado en la media de los valores reales ",
  "del conjunto de prueba.\n",
  sep = ""
)

cat(
  "La evaluación corresponde a pronósticos de un paso adelante, ",
  "utilizando el valor real del mes anterior como predictor.\n",
  sep = ""
)


# PASO 9: Exportar los resultados de la evaluación

# Crear la carpeta de destino si no existe

dir.create(
  file.path("resultados", "tablas"),
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Guardar la comparación general de los tres métodos

write.csv(
  data.frame(
    metodo = rownames(comparacion_final),
    comparacion_final,
    row.names = NULL,
    check.names = FALSE
  ),
  file.path("resultados", "tablas", "comparacion_modelos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 2. Guardar las predicciones y errores mensuales sin redondear

write.csv(
  evaluacion_mensual,
  file.path("resultados", "tablas", "predicciones_modelos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 3. Guardar las métricas de evaluación con su precisión completa

write.csv(
  data.frame(
    metodo = rownames(metricas_prueba),
    as.data.frame(metricas_prueba),
    row.names = NULL,
    check.names = FALSE
  ),
  file.path("resultados", "tablas", "metricas_evaluacion.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n--- EXPORTACIÓN DE RESULTADOS ---\n")
cat("Comparación de modelos guardada correctamente.\n")
cat("Predicciones mensuales guardadas correctamente.\n")
cat("Métricas de evaluación guardadas correctamente.\n")
cat("Ubicación: resultados/tablas/\n")


# EXPORTAR GRAFICO DE COMPARACION MAE

ruta_figuras <- file.path("resultados", "figuras")

dir.create(
  ruta_figuras,
  recursive = TRUE,
  showWarnings = FALSE
)

png(
  filename = file.path(ruta_figuras, "comparacion_mae.png"),
  width = 1200,
  height = 800,
  res = 150
)

par(mar = c(7, 5, 4, 2))

barplot(
  comparacion_final[
    c("regresion_lineal", "arbol_regresion", "referencia_mes_anterior"),
    "MAE"
  ],
  names.arg = c(
    "Regresion lineal",
    "Arbol de regresion",
    "Referencia"
  ),
  col = c("#3B82F6", "#14B8A6", "#F59E0B"),
  main = "Comparacion del error absoluto medio (MAE)",
  ylab = "MAE (unidades)",
  xlab = "",
  las = 1,
  cex.names = 1.1,
  cex.main = 1.3,
  ylim = c(
    0,
    max(comparacion_final[, "MAE"]) * 1.2
  )
)

# IMPORTANTE: cerrar el dispositivo para guardar el PNG
dev.off()

cat("Grafico comparacion_mae.png exportado correctamente.\n")
