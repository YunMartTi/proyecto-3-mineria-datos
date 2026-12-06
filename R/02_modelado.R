# Entrenamiento y ajuste de modelos.

# Comparar dos fórmulas con validación cronológica
formulas_lineales <- list(
  solo_rezago = unidades ~ unidades_mes_anterior,
  rezago_e_indice = unidades ~ unidades_mes_anterior + indice_mes
)

n_inicial <- 12
filas_validacion <- seq.int(n_inicial + 1, nrow(entrenamiento_modelo))

resultados_validacion <- lapply(names(formulas_lineales), function(nombre) {
  errores <- vapply(filas_validacion, function(fila) {
    historial <- entrenamiento_modelo[seq_len(fila - 1), ]
    mes_siguiente <- entrenamiento_modelo[fila, ]
    
    modelo <- lm(formulas_lineales[[nombre]], data = historial)
    pronostico <- predict(modelo, newdata = mes_siguiente)
    
    mes_siguiente$unidades - pronostico
  }, numeric(1))
  
  data.frame(
    formula = nombre,
    meses_validados = length(errores),
    MAE = mean(abs(errores)),
    RMSE = sqrt(mean(errores^2))
  )
})

comparacion_lineal <- do.call(rbind, resultados_validacion)
print(comparacion_lineal, row.names = FALSE)

cat("En esta comparación elegimos solo_rezago porque obtuvo menor MAE y menor RMSE 
    al pronosticar los mismos 11 meses")


# Ajustar la fórmula seleccionada con todo el entrenamiento

modelo_lineal_final <- lm(
  unidades ~ unidades_mes_anterior,
  data = entrenamiento_modelo
)

cat("Meses usados en el ajuste final:", nobs(modelo_lineal_final), "\n")
print(coef(modelo_lineal_final))

# Guardar el modelo final de regresión lineal

dir.create(
  file.path("resultados", "modelos"),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  modelo_lineal_final,
  file.path("resultados", "modelos", "modelo_lineal.rds")
)

cat("Modelo de regresión lineal guardado correctamente.\n")
