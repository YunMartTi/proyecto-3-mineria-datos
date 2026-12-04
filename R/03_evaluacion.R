# Comparación en prueba e interpretación.

# Pronosticar los seis meses de prueba con el modelo ya ajustado

# 1. Genera los pronósticos y revisa el error por mes

prediccion_lineal <- predict(modelo_lineal_final, newdata = prueba_modelo)

evaluacion_mensual <- data.frame(
  mes = prueba_modelo$mes,
  real = prueba_modelo$unidades,
  prediccion_lineal = round(as.numeric(prediccion_lineal), 2),
  error_lineal = round(prueba_modelo$unidades - prediccion_lineal, 2)
)

print(evaluacion_mensual, row.names = FALSE)

# 2. Calcula las métricas y compara con la referencia

calcular_metricas <- function(real, pronosticado) {
  errores <- real - pronosticado
  
  c(
    MAE = mean(abs(errores)),
    RMSE = sqrt(mean(errores^2)),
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

