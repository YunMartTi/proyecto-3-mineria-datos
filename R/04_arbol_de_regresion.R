
# ============================================================
# ARBOL DE REGRESION
# Proyecto III - Mineria de Datos
# ============================================================

# Cargar las librerias necesarias
library(rpart)
library(rpart.plot)


# ============================================================
# 1. COMPROBACIONES INICIALES
# ============================================================

objetos_necesarios <- c("entrenamiento_modelo", "prueba_modelo")

objetos_faltantes <- objetos_necesarios[
  !vapply(objetos_necesarios, exists, logical(1), inherits = TRUE)
]

if (length(objetos_faltantes) > 0) {
  stop(
    paste(
      "No se encontraron:", paste(objetos_faltantes, collapse = ", "),
      ". Primero ejecuta R/01_eda.R."
    ),
    call. = FALSE
  )
}

columnas_necesarias <- c(
  "unidades",
  "unidades_mes_anterior",
  "indice_mes"
)

if (!all(columnas_necesarias %in% names(entrenamiento_modelo))) {
  stop("Faltan columnas necesarias en entrenamiento_modelo.", call. = FALSE)
}

if (!all(columnas_necesarias %in% names(prueba_modelo))) {
  stop("Faltan columnas necesarias en prueba_modelo.", call. = FALSE)
}

if (anyNA(entrenamiento_modelo[columnas_necesarias])) {
  stop("Hay valores faltantes en las variables del entrenamiento.", call. = FALSE)
}

if (nrow(entrenamiento_modelo) < 13) {
  stop("Se necesitan al menos 13 meses utilizables para la validacion cronologica.")
}

cat("\nCantidad de meses utilizables para entrenar:",
    nrow(entrenamiento_modelo), "\n")
cat("Cantidad de meses para prueba:", nrow(prueba_modelo), "\n")

if (nrow(entrenamiento_modelo) != 23 || nrow(prueba_modelo) != 6) {
  warning(
    "El traspaso tecnico espera 23 meses de entrenamiento y 6 de prueba. ",
    "Verifica que se haya aplicado el corte cronologico 80/20."
  )
}


# ============================================================
# 2. DEFINICION DE FORMULAS Y CONFIGURACIONES
# ============================================================

formulas_arbol <- list(
  solo_rezago = unidades ~ unidades_mes_anterior,
  rezago_e_indice = unidades ~ unidades_mes_anterior + indice_mes
)

profundidades <- c(1, 2, 3)

configuraciones <- expand.grid(
  formula = names(formulas_arbol),
  maxdepth = profundidades,
  stringsAsFactors = FALSE
)

configuraciones$cp <- 0.001


# ============================================================
# 3. VALIDACION CRONOLOGICA CON VENTANAS EXPANSIVAS
# ============================================================

n_inicial <- 12

filas_validacion <- seq.int(
  from = n_inicial + 1,
  to = nrow(entrenamiento_modelo)
)

resultados_validacion <- lapply(seq_len(nrow(configuraciones)), function(i) {
  
  nombre_formula <- configuraciones$formula[i]
  profundidad <- configuraciones$maxdepth[i]
  cp_configuracion <- configuraciones$cp[i]
  
  errores <- vapply(filas_validacion, function(fila) {
    
    historial <- entrenamiento_modelo[seq_len(fila - 1), ]
    mes_siguiente <- entrenamiento_modelo[fila, , drop = FALSE]
    
    modelo <- rpart(
      formula = formulas_arbol[[nombre_formula]],
      data = historial,
      method = "anova",
      control = rpart.control(
        cp = cp_configuracion,
        maxdepth = profundidad,
        minsplit = 4,
        minbucket = 2,
        xval = 0
      )
    )
    
    pronostico <- predict(modelo, newdata = mes_siguiente)
    
    mes_siguiente$unidades - as.numeric(pronostico)
    
  }, numeric(1))
  
  data.frame(
    formula = nombre_formula,
    maxdepth = profundidad,
    cp = cp_configuracion,
    meses_validados = length(errores),
    MAE = mean(abs(errores)),
    RMSE = sqrt(mean(errores^2))
  )
})

tabla_validacion_arbol <- do.call(rbind, resultados_validacion)

tabla_validacion_arbol <- tabla_validacion_arbol[
  order(tabla_validacion_arbol$MAE, tabla_validacion_arbol$RMSE),
]

rownames(tabla_validacion_arbol) <- NULL

cat("\nRESULTADOS DE LA VALIDACION CRONOLOGICA\n")
print(tabla_validacion_arbol, row.names = FALSE)


# ============================================================
# 4. SELECCION DE LA MEJOR CONFIGURACION
# ============================================================

mejor_configuracion <- tabla_validacion_arbol[1, ]

cat("\nMEJOR CONFIGURACION\n")
print(mejor_configuracion, row.names = FALSE)

cat(
  "\nLa seleccion se realiza con el menor MAE. ",
  "El RMSE se utiliza como criterio complementario.\n",
  sep = ""
)


# ============================================================
# 5. ENTRENAMIENTO DEL MODELO DEFINITIVO
# ============================================================

modelo_arbol_final <- rpart(
  formula = formulas_arbol[[mejor_configuracion$formula]],
  data = entrenamiento_modelo,
  method = "anova",
  control = rpart.control(
    cp = mejor_configuracion$cp,
    maxdepth = mejor_configuracion$maxdepth,
    minsplit = 4,
    minbucket = 2,
    xval = 0
  )
)

cat("\nMODELO DE ARBOL DE REGRESION DEFINITIVO\n")
print(modelo_arbol_final)


# ============================================================
# 6. EXPORTAR EL MODELO ENTRENADO
# ============================================================

dir.create(
  file.path("resultados", "modelos"),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  modelo_arbol_final,
  file.path("resultados", "modelos", "modelo_arbol.rds")
)

cat("\nModelo de arbol guardado correctamente.\n")


# ============================================================
# 7. VISUALIZAR Y EXPORTAR EL ARBOL DE REGRESION
# ============================================================

dir.create(
  file.path("resultados", "figuras"),
  recursive = TRUE,
  showWarnings = FALSE
)

# Guardar la figura en PNG
png(
  filename = file.path(
    "resultados", "figuras", "arbol_regresion.png"
  ),
  width = 1800,
  height = 1200,
  res = 180
)

rpart.plot(
  modelo_arbol_final,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Arbol de regresion - Ventas mensuales de Bikes"
)

dev.off()

# Mostrar nuevamente la figura en el dispositivo activo
rpart.plot(
  modelo_arbol_final,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  main = "Arbol de regresion - Ventas mensuales de Bikes"
)

cat("\nFigura del arbol exportada correctamente.\n")

cat("\nREGLAS Y ESTRUCTURA DEL ARBOL\n")
print(modelo_arbol_final)


# ============================================================
# 8. IMPORTANCIA DE LAS VARIABLES
# ============================================================

importancia_arbol <- modelo_arbol_final$variable.importance

cat("\nIMPORTANCIA DE LAS VARIABLES\n")

if (is.null(importancia_arbol) || length(importancia_arbol) == 0) {
  
  cat(
    "El arbol no genero divisiones; ",
    "no hay importancia de variables que mostrar.\n"
  )
  
  tabla_importancia <- data.frame(
    variable = character(),
    importancia = numeric()
  )
  
} else {
  
  importancia_arbol <- sort(importancia_arbol, decreasing = TRUE)
  
  tabla_importancia <- data.frame(
    variable = names(importancia_arbol),
    importancia = as.numeric(importancia_arbol),
    row.names = NULL
  )
  
  print(tabla_importancia, row.names = FALSE)
  
  # Exportar grafico de importancia
  png(
    filename = file.path(
      "resultados", "figuras", "importancia_variables.png"
    ),
    width = 1400,
    height = 1000,
    res = 180
  )
  
  barplot(
    importancia_arbol,
    main = "Importancia de las variables - Arbol de regresion",
    xlab = "Variables",
    ylab = "Importancia",
    col = "skyblue",
    border = "black",
    las = 2
  )
  
  dev.off()
  
  # Mostrar el grafico en el dispositivo activo
  barplot(
    importancia_arbol,
    main = "Importancia de las variables - Arbol de regresion",
    xlab = "Variables",
    ylab = "Importancia",
    col = "skyblue",
    border = "black",
    las = 2
  )
  
  cat("\nFigura de importancia exportada correctamente.\n")
}


# ============================================================
# 9. EXPORTAR TABLA DE IMPORTANCIA
# ============================================================

dir.create(
  file.path("resultados", "tablas"),
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  tabla_importancia,
  file = file.path(
    "resultados", "tablas", "importancia_variables.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\nTabla de importancia exportada correctamente.\n")


# ============================================================
# 10. PREDICCIONES PARA LOS SEIS MESES DE PRUEBA
# ============================================================

prediccion_arbol <- predict(
  modelo_arbol_final,
  newdata = prueba_modelo
)

evaluacion_arbol_mensual <- data.frame(
  mes = prueba_modelo$mes,
  real = prueba_modelo$unidades,
  prediccion_arbol = as.numeric(prediccion_arbol),
  error_arbol = prueba_modelo$unidades - as.numeric(prediccion_arbol)
)

cat("\nPREDICCIONES DEL ARBOL EN LOS MESES DE PRUEBA\n")

print(
  transform(
    evaluacion_arbol_mensual,
    prediccion_arbol = round(prediccion_arbol, 2),
    error_arbol = round(error_arbol, 2)
  ),
  row.names = FALSE
)


# ============================================================
# 11. METRICAS DEL ARBOL EN EL CONJUNTO DE PRUEBA
# ============================================================

errores_arbol <- prueba_modelo$unidades - as.numeric(prediccion_arbol)

ecm_arbol <- mean(errores_arbol^2)

metricas_arbol_prueba <- c(
  MAE = mean(abs(errores_arbol)),
  ECM = ecm_arbol,
  RMSE = sqrt(ecm_arbol),
  R2 = 1 - sum(errores_arbol^2) /
    sum((prueba_modelo$unidades - mean(prueba_modelo$unidades))^2)
)

cat("\nMETRICAS DEL ARBOL EN PRUEBA\n")
print(round(metricas_arbol_prueba, 2))

cat("\nProceso del arbol de regresion finalizado correctamente.\n")
