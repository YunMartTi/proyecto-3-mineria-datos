# Comparación en prueba e interpretación.

# Pronosticar los seis meses de prueba con el modelo ya ajustado

# 1. Genera los pronósticos y revisa el error por mes

prediccion_lineal <- predict(modelo_lineal_final, newdata = prueba_modelo)

evaluacion_mensual <- data.frame(
  mes = prueba_modelo$mes,
  real = prueba_modelo$unidades,
  prediccion_lineal = as.numeric(prediccion_lineal),
  error_lineal = prueba_modelo$unidades - prediccion_lineal,
  error_cuadrado = (prueba_modelo$unidades - prediccion_lineal)^2
)

tabla_evaluacion <- transform(
  evaluacion_mensual,
  prediccion_lineal = round(prediccion_lineal, 2),
  error_lineal = round(error_lineal, 2),
  error_cuadrado = round(error_cuadrado, 2)
)
print(tabla_evaluacion, row.names = FALSE)

View(tabla_evaluacion)

# 2. Calcula las métricas y compara con la referencia

calcular_metricas <- function(real, pronosticado) {
  errores <- real - pronosticado
  ecm <- mean(errores^2)
  
  c(
    MAE = mean(abs(errores)),
    ECM = ecm,
    RMSE = sqrt(ecm),
    R2 = 1 - sum(errores^2) / sum((real - mean(real))^2)
  )
}

unidades_reales <- prueba_modelo$unidades
prediccion_referencia <- prueba_modelo$unidades_mes_anterior

metricas_prueba <- rbind(
  regresion_lineal = calcular_metricas(unidades_reales, prediccion_lineal),
  referencia_mes_anterior = calcular_metricas(
    unidades_reales,
    prediccion_referencia
  )
)

print(round(metricas_prueba, 2))

