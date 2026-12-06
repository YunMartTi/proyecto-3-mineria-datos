# PASO 1: Cargar los datos y comprobar sus dimensiones
source("R/01_datos.R")
datos <- cargar_datos()

print(dim(datos))

# PASO 2: Revisar tipos y cardinalidad de los datos

tipos <- vapply(datos, function(columna) class(columna)[1L], character(1)) # Cuenta las columnas por tipo
table(tipos) # cuántas veces aparece cada clase.

columnas_clave <- intersect(          # reúne los seis nombres que queremos inspeccionar en un vector.
  c("id_venta", "numero_orden", "linea_orden", "fecha_orden",
    "cantidad", "ventas_estimadas"), 
  names(datos) # Nombres de todas las columnas del CSV
)

data.frame( # construye la tabla del resumen.
  columna = columnas_clave,
  tipo = unname(tipos[columnas_clave]),
  valores_distintos = vapply(
    datos[columnas_clave],
    function(columna) length(unique(columna[!is.na(columna)])),
    integer(1)
  ),
  row.names = NULL # deja que R numere las filas de la tabla automáticamente.
)


# PASO 3: Comprobacion de si hay faltantes y/o duplicados.

nulos <- colSums(is.na(datos)) # Revisar cada celda y delvuelve cada vez que R encuentre un faltante.

cat("Total de valores faltantes:", sum(nulos), "\n")
cat("Filas completamente duplicadas:", sum(duplicated(datos)), "\n")
cat(
  "Combinaciones repetidas de pedido y línea:",
  sum(duplicated(datos[c("numero_orden", "linea_orden")])),
  "\n"
)

sort(nulos[nulos > 0], decreasing = TRUE)

# PASO 4: comprobar cuántos meses con ventas tiene cada categoría para así decidir 
  #si podemos realizar el pronosticos del proximo mes.

fecha_orden <- as.Date(
  substr(datos$fecha_orden, 1, 10),
  format = "%Y-%m-%d"
) # Extrae los valores de las fechas en string y les da formato fecha.

stopifnot(!anyNA(fecha_orden)) # Se detiene si alguna fecha queda sin convertir.

mes_orden <- format(fecha_orden, "%Y-%m")

print(range(fecha_orden))
print(length(unique(mes_orden)))

# Paso 5: Recupera la categoría del producto

columnas_categoria <- grep("^categoria_", names(datos), value = TRUE) # grep busca los nombres que inician con categoria dentro del vector de texto
print(columnas_categoria)

indicadores_categoria <- datos[columnas_categoria]

stopifnot(
  length(columnas_categoria) > 0,
  all(unlist(indicadores_categoria, use.names = FALSE) %in% c(0, 1)),
  all(rowSums(indicadores_categoria) == 1)
)

# Recuperamos la categoría de cada linea de pedido

posicion_categoria <- max.col(as.matrix(indicadores_categoria))
categoria <- sub("^categoria_", "", columnas_categoria[posicion_categoria]) 

# Paso 6: revisar la cobertura mensual por categoria.

meses_calendario <- format(
  seq(
    as.Date(paste0(min(mes_orden), "-01")),
    as.Date(paste0(max(mes_orden), "-01")),
    by = "month"
  ),
  "%Y-%m"
)

lineas_por_mes <- table(
  mes = factor(mes_orden, levels = meses_calendario),
  categoria = categoria
)

print(lineas_por_mes)

print(data.frame(
  categoria = colnames(lineas_por_mes),
  meses_con_ventas = colSums(lineas_por_mes > 0),
  meses_sin_registros = colSums(lineas_por_mes == 0),
  row.names = NULL
))

# Segun la tabla, la categoría Bikes es la categoría con mejor cobertura para el pronóstico, ya 
# que, tiene registros en los 30 meses consecutivos. 
# Guiandonos por el resultado anterior plantearemos la pregunta "¿cuántas bicicletas se venderán el próximo mes?"

# PASO 7: construir la serie mensual de bicicletas

# 1. Recupera la cantidad original

ventas_originales <- read.csv(file.path("datos", "fact_sales.csv")) # para recuperar cuántas bicicletas se vendieron 
  #realmente en cada línea de pedido. El Lab 4 había estandarizado la columna cantidad en data_process.csv

stopifnot(
  !anyNA(ventas_originales$sales_id),
  anyDuplicated(ventas_originales$sales_id) == 0
)

# Match
posicion_venta <- match(datos$id_venta, ventas_originales$sales_id)
stopifnot(!anyNA(posicion_venta))

# Proceso de recuperación de la cantidad original.

cantidad_original <- ventas_originales$ORDER_QUANTITY[posicion_venta]
stopifnot(!anyNA(cantidad_original))

print(table(cantidad_original))

# 2. Suma las unidades de bicicletas por mes

es_bicicleta <- categoria == "Bikes"

ventas_mensuales_bikes <- aggregate( # aggregate() agrupa las líneas por mes y suma sus unidades originales.
  unidades ~ mes,
  data = data.frame(
    mes = mes_orden[es_bicicleta],
    unidades = cantidad_original[es_bicicleta]
  ),
  FUN = sum # le indica a aggregate() que sume los valores de cada grupo.
)

print(ventas_mensuales_bikes)
cat("30 observaciones consecutivas, de enero de 2020 a junio de 2022, las cuales suben de 184 a 1.157 unidades") 

# PASO 8: Grafica la serie mensual

ventas_mensuales_bikes$fecha_mes <- as.Date(
  paste0(ventas_mensuales_bikes$mes, "-01")
)

# Aumentar el margen inferior para las etiquetas verticales
margen_original <- par("mar")
par(mar = c(7, 4, 4, 2) + 0.1)

plot(
  unidades ~ fecha_mes,
  data = ventas_mensuales_bikes,
  type = "o",
  col = "steelblue",
  xaxt = "n",
  xlab = "",
  ylab = "Bicicletas vendidas",
  main = "Ventas mensuales de bicicletas"
)

axis.Date(
  side = 1,
  x = ventas_mensuales_bikes$fecha_mes,
  at = ventas_mensuales_bikes$fecha_mes,
  format = "%Y-%m",
  las = 2,
  cex.axis = 0.75
)

mtext("Mes", side = 1, line = 5)
par(mar = margen_original)

# PASO 9: Dividir la serie por porcentaje en orden cronológico

serie_ordenada <- ventas_mensuales_bikes[
  order(ventas_mensuales_bikes$fecha_mes),
]

proporcion_entrenamiento <- 0.80
n_meses <- nrow(serie_ordenada)
n_entrenamiento <- floor(proporcion_entrenamiento * n_meses)

indices_entrenamiento <- seq_len(n_entrenamiento) # Generar los índices (del 1 al 24)

entrenamiento <- serie_ordenada[indices_entrenamiento, ]
prueba <- serie_ordenada[-indices_entrenamiento, ] #Excluir los meses de prueba

# Verificar la cantidad de meses y el rango de cada conjunto

cat("Meses de entrenamiento:", nrow(entrenamiento), "\n")
print(range(entrenamiento$fecha_mes))

cat("Meses de prueba:", nrow(prueba), "\n")
print(range(prueba$fecha_mes))

############################ PASO 10: Identificación y análisis de valores atípicos ############################

# 1. Calcular los cuartiles y límites mediante el rango intercuartílico (IQR)
# Se utiliza únicamente el conjunto de entrenamiento.

q1 <- unname(quantile(
  entrenamiento$unidades,
  probs = 0.25,
  na.rm = TRUE,
  type = 7
))

q3 <- unname(quantile(
  entrenamiento$unidades,
  probs = 0.75,
  na.rm = TRUE,
  type = 7
))

rango_intercuartilico <- q3 - q1

limite_inferior <- q1 - 1.5 * rango_intercuartilico
limite_superior <- q3 + 1.5 * rango_intercuartilico

cat("\n--- LÍMITES DEL RANGO INTERCUARTÍLICO ---\n")

print(data.frame(
  Q1 = q1,
  Q3 = q3,
  Rango_IQR = rango_intercuartilico,
  Limite_inferior = limite_inferior,
  Limite_superior = limite_superior
))

# 2. Identificar los meses que presentan valores atípicos.

meses_atipicos <- subset(
  entrenamiento,
  unidades < limite_inferior | unidades > limite_superior,
  select = c(mes, unidades)
)

cat("\n--- MESES IDENTIFICADOS COMO ATÍPICOS ---\n")

print(meses_atipicos, row.names = FALSE)

# 3. Construir el boxplot utilizando exactamente los mismos
# cuartiles y límites calculados mediante el método IQR.

datos_boxplot <- entrenamiento$unidades

valores_validos <- datos_boxplot[
  datos_boxplot >= limite_inferior &
    datos_boxplot <= limite_superior
]

valores_atipicos <- datos_boxplot[
  datos_boxplot < limite_inferior |
    datos_boxplot > limite_superior
]

estadisticas_boxplot <- matrix(
  c(
    min(valores_validos),
    q1,
    median(datos_boxplot),
    q3,
    max(valores_validos)
  ),
  ncol = 1
)

rownames(estadisticas_boxplot) <- c(
  "Inferior",
  "Q1",
  "Mediana",
  "Q3",
  "Superior"
)

bxp(
  list(
    stats = estadisticas_boxplot,
    n = length(datos_boxplot),
    conf = matrix(c(NA_real_, NA_real_), ncol = 1),
    out = valores_atipicos,
    group = rep(1, length(valores_atipicos)),
    names = "Entrenamiento"
  ),
  col = "lightblue",
  ylab = "Bicicletas vendidas",
  main = "Valores atípicos en las ventas mensuales de bicicletas",
  pch = 19,
  cex = 1.1
)

# 4. Revisar las líneas de pedido detrás de los meses identificados.

seleccion <- es_bicicleta & mes_orden %in% meses_atipicos$mes

detalle_atipicos <- data.frame(
  mes = mes_orden[seleccion],
  fecha = fecha_orden[seleccion],
  pedido = datos$numero_orden[seleccion],
  unidades = cantidad_original[seleccion]
)

# 5. Resumir las unidades, líneas, pedidos y días con ventas por mes.

resumen_atipicos <- do.call(
  rbind,
  lapply(
    split(detalle_atipicos, detalle_atipicos$mes),
    function(mes) {
      data.frame(
        mes = mes$mes[1],
        unidades = sum(mes$unidades),
        lineas = nrow(mes),
        pedidos = length(unique(mes$pedido)),
        dias_con_ventas = length(unique(mes$fecha)),
        cantidades_invalidas = sum(
          !is.finite(mes$unidades) |
            mes$unidades <= 0 |
            mes$unidades != floor(mes$unidades)
        )
      )
    }
  )
)

cat("\n--- DETALLE DE LOS MESES ATÍPICOS ---\n")

print(resumen_atipicos, row.names = FALSE)

# 6. Examinar los cinco días con mayor cantidad de unidades vendidas
# durante diciembre de 2021.

if ("2021-12" %in% detalle_atipicos$mes) {
  
  ventas_diarias_diciembre <- aggregate(
    unidades ~ fecha,
    data = subset(detalle_atipicos, mes == "2021-12"),
    FUN = sum
  )
  
  ventas_diarias_diciembre <- ventas_diarias_diciembre[
    order(
      ventas_diarias_diciembre$unidades,
      decreasing = TRUE
    ),
  ]
  
  cat("\n--- CINCO DÍAS CON MAYORES VENTAS EN DICIEMBRE ---\n")
  
  print(head(ventas_diarias_diciembre, 5))
}

# Interpretación:
# Los valores identificados como atípicos corresponden a meses
# con actividad comercial y cantidades válidas.
# Por lo tanto, se conservan en el conjunto de datos.


############################ PASO 11: Preparación de predictores y análisis de correlación ############################

# 1. Crear las variables predictoras.

datos_modelo <- serie_ordenada

datos_modelo$indice_mes <- seq_len(nrow(datos_modelo))

datos_modelo$unidades_mes_anterior <- c(
  NA,
  head(datos_modelo$unidades, -1)
)

cat("\n--- PRIMERAS OBSERVACIONES DEL MODELO ---\n")

print(head(datos_modelo[
  c("mes", "unidades", "indice_mes", "unidades_mes_anterior")
]))

# 2. Aplicar la división temporal a la tabla de modelado.

entrenamiento_modelo <- datos_modelo[indices_entrenamiento, ]

prueba_modelo <- datos_modelo[-indices_entrenamiento, ]

# Eliminar del entrenamiento el primer mes porque no tiene rezago.

entrenamiento_modelo <- subset(
  entrenamiento_modelo,
  !is.na(unidades_mes_anterior)
)

cat(
  "\nMeses de entrenamiento utilizables:",
  nrow(entrenamiento_modelo),
  "\n"
)

cat(
  "Meses de prueba:",
  nrow(prueba_modelo),
  "\n"
)

cat("\n--- OBSERVACIONES DEL CONJUNTO DE PRUEBA ---\n")

print(
  prueba_modelo[
    c("mes", "unidades", "unidades_mes_anterior")
  ]
)

# 3. Calcular la correlación de Pearson entre las variables.
# Se utilizan únicamente las observaciones del entrenamiento.

variables_correlacion <- c(
  "unidades",
  "indice_mes",
  "unidades_mes_anterior"
)

matriz_correlacion <- cor(
  entrenamiento_modelo[variables_correlacion],
  method = "pearson",
  use = "complete.obs"
)

cat("\n--- MATRIZ DE CORRELACIÓN DE PEARSON ---\n")

print(round(matriz_correlacion, 3))

cat(
  "\nInterpretación: las unidades vendidas presentan una asociación ",
  "positiva con el índice mensual y con las unidades del mes anterior.\n"
)

cat(
  "También existe una correlación elevada entre los dos predictores, ",
  "por lo que esta relación debe considerarse al interpretar los modelos.\n"
)