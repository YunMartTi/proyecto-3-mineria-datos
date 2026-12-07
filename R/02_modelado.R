
# ENTRENAMIENTO Y AJUSTE DE MODELOS

# Comparar dos formulas mediante validacion cronologica expansiva.

formulas_lineales <- list(
  solo_rezago = unidades ~ unidades_mes_anterior,
  rezago_e_indice = unidades ~ unidades_mes_anterior + indice_mes
)

# Definir la cantidad inicial de observaciones para entrenar.

n_inicial <- 12

filas_validacion <- seq.int(
  n_inicial + 1,
  nrow(entrenamiento_modelo)
)

# Evaluar cada formula utilizando los meses posteriores.

resultados_validacion <- lapply(names(formulas_lineales), function(nombre) {
  errores <- vapply(filas_validacion, function(fila) {
    
    historial <- entrenamiento_modelo[seq_len(fila - 1), ]
    mes_siguiente <- entrenamiento_modelo[fila, ]
    
    modelo <- lm(formulas_lineales[[nombre]], data = historial)
    
    pronostico <- predict(
      modelo,
      newdata = mes_siguiente
    )
    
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

cat("\n--- COMPARACION DE MODELOS LINEALES ---\n")
print(comparacion_lineal, row.names = FALSE)

# Seleccionar la formula con menor MAE.

formula_seleccionada <- comparacion_lineal$formula[
  which.min(comparacion_lineal$MAE)
]

cat(
  "\nFormula seleccionada:",
  formula_seleccionada,
  "\n"
)

# Ajustar el modelo seleccionado con todo el entrenamiento.

modelo_lineal_final <- lm(
  formulas_lineales[[formula_seleccionada]],
  data = entrenamiento_modelo
)

cat(
  "Meses usados en el ajuste final:",
  nobs(modelo_lineal_final),
  "\n"
)

print(coef(modelo_lineal_final))

# Guardar el modelo final de regresion lineal.

dir.create(
  file.path("resultados", "modelos"),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  modelo_lineal_final,
  file.path("resultados", "modelos", "modelo_lineal.rds")
)

cat("\nModelo de regresion lineal guardado correctamente.\n")
