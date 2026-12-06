
# ============================================================
# ANALISIS EXPLORATORIO Y PREPARACION DE DATOS
# Proyecto III - Mineria de Datos
# ============================================================


# ============================================================
# PASO 1: CARGAR LOS DATOS Y COMPROBAR SUS DIMENSIONES
# ============================================================

source("R/01_datos.R")

datos <- cargar_datos()

print(dim(datos))


# ============================================================
# PASO 2: REVISAR TIPOS Y CARDINALIDAD DE LOS DATOS
# ============================================================

tipos <- vapply(
  datos,
  function(columna) class(columna)[1L],
  character(1)
)

table(tipos)

columnas_clave <- intersect(
  c(
    "id_venta",
    "numero_orden",
    "linea_orden",
    "fecha_orden",
    "cantidad",
    "ventas_estimadas"
  ),
  names(datos)
)

data.frame(
  columna = columnas_clave,
  tipo = unname(tipos[columnas_clave]),
  valores_distintos = vapply(
    datos[columnas_clave],
    function(columna) {
      length(unique(columna[!is.na(columna)]))
    },
    integer(1)
  ),
  row.names = NULL
)


# ============================================================
# PASO 3: COMPROBAR VALORES FALTANTES Y DUPLICADOS
# ============================================================

nulos <- colSums(is.na(datos))

cat("Total de valores faltantes:", sum(nulos), "\n")

cat(
  "Filas completamente duplicadas:",
  sum(duplicated(datos)),
  "\n"
)

cat(
  "Combinaciones repetidas de pedido y línea:",
  sum(duplicated(datos[c("numero_orden", "linea_orden")])),
  "\n"
)

sort(nulos[nulos > 0], decreasing = TRUE)


# ============================================================
# PASO 4: COMPROBAR LA COBERTURA TEMPORAL DE LOS DATOS
# ============================================================

fecha_orden <- as.Date(
  substr(datos$fecha_orden, 1, 10),
  format = "%Y-%m-%d"
)

stopifnot(!anyNA(fecha_orden))

mes_orden <- format(fecha_orden, "%Y-%m")

print(range(fecha_orden))
print(length(unique(mes_orden)))


# ============================================================
# PASO 5: RECUPERAR LA CATEGORIA DEL PRODUCTO
# ============================================================

columnas_categoria <- grep(
  "^categoria_",
  names(datos),
  value = TRUE
)

print(columnas_categoria)

indicadores_categoria <- datos[columnas_categoria]

stopifnot(
  length(columnas_categoria) > 0,
  all(unlist(indicadores_categoria, use.names = FALSE) %in% c(0, 1)),
  all(rowSums(indicadores_categoria) == 1)
)

posicion_categoria <- max.col(as.matrix(indicadores_categoria))

categoria <- sub(
  "^categoria_",
  "",
  columnas_categoria[posicion_categoria]
)


# ============================================================
# PASO 6: REVISAR LA COBERTURA MENSUAL POR CATEGORIA
# ============================================================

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

print(
  data.frame(
    categoria = colnames(lineas_por_mes),
    meses_con_ventas = colSums(lineas_por_mes > 0),
    meses_sin_registros = colSums(lineas_por_mes == 0),
    row.names = NULL
  )
)

# Segun la tabla, Bikes es la categoria con mejor cobertura
# para el pronostico, ya que tiene registros en los 30 meses
# consecutivos.
#
# Pregunta del proyecto:
# ¿Cuantas bicicletas se venderan el proximo mes?


# ============================================================
# PASO 7: CONSTRUIR LA SERIE MENSUAL DE BICICLETAS
# ============================================================

# Recuperar la cantidad original de unidades vendidas.
# La columna cantidad de data_process.csv fue estandarizada
# durante el Laboratorio 4.

ventas_originales <- read.csv(
  file.path("datos", "fact_sales.csv")
)

stopifnot(
  !anyNA(ventas_originales$sales_id),
  anyDuplicated(ventas_originales$sales_id) == 0
)

# Relacionar los registros procesados con las ventas originales.

posicion_venta <- match(
  datos$id_venta,
  ventas_originales$sales_id
)

stopifnot(!anyNA(posicion_venta))

cantidad_original <- ventas_originales$ORDER_QUANTITY[posicion_venta]

stopifnot(!anyNA(cantidad_original))

print(table(cantidad_original))


# Sumar las unidades originales de bicicletas por mes.

es_bicicleta <- categoria == "Bikes"

ventas_mensuales_bikes <- aggregate(
  unidades ~ mes,
  data = data.frame(
    mes = mes_orden[es_bicicleta],
    unidades = cantidad_original[es_bicicleta]
  ),
  FUN = sum
)

print(ventas_mensuales_bikes)

cat(
  "30 observaciones consecutivas, de enero de 2020 a junio de 2022."
)


# ============================================================
# PASO 8: GRAFICAR Y EXPORTAR LA SERIE MENSUAL
# ============================================================

ventas_mensuales_bikes$fecha_mes <- as.Date(
  paste0(ventas_mensuales_bikes$mes, "-01")
)

# Crear la carpeta de figuras si no existe.

dir.create(
  file.path("resultados", "figuras"),
  recursive = TRUE,
  showWarnings = FALSE
)

# Funcion para generar el grafico de evolucion mensual.

graficar_evolucion_mensual <- function() {
  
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
}

# Exportar el grafico.

png(
  filename = file.path(
    "resultados", "figuras", "evolucion_mensual.png"
  ),
  width = 1800,
  height = 1000,
  res = 180
)

graficar_evolucion_mensual()

dev.off()

# Mostrar el grafico en RStudio.

graficar_evolucion_mensual()

cat("\nGrafico de evolucion mensual exportado correctamente.\n")


# ============================================================
# PASO 9: DIVIDIR LA SERIE EN ENTRENAMIENTO Y PRUEBA
# ============================================================

serie_ordenada <- ventas_mensuales_bikes[
  order(ventas_mensuales_bikes$fecha_mes),
]

proporcion_entrenamiento <- 0.80

n_meses <- nrow(serie_ordenada)

n_entrenamiento <- floor(
  proporcion_entrenamiento * n_meses
)

indices_entrenamiento <- seq_len(n_entrenamiento)

entrenamiento <- serie_ordenada[
  indices_entrenamiento,
]

prueba <- serie_ordenada[
  -indices_entrenamiento,
]

cat(
  "Meses de entrenamiento:",
  nrow(entrenamiento),
  "\n"
)

print(range(entrenamiento$fecha_mes))

cat(
  "Meses de prueba:",
  nrow(prueba),
  "\n"
)

print(range(prueba$fecha_mes))


# ============================================================
# PASO 10: IDENTIFICACION Y ANALISIS DE VALORES ATIPICOS
# ============================================================

# Calcular cuartiles y limites mediante IQR.
# Se utiliza unicamente el conjunto de entrenamiento.

q1 <- unname(
  quantile(
    entrenamiento$unidades,
    probs = 0.25,
    na.rm = TRUE,
    type = 7
  )
)

q3 <- unname(
  quantile(
    entrenamiento$unidades,
    probs = 0.75,
    na.rm = TRUE,
    type = 7
  )
)

rango_intercuartilico <- q3 - q1

limite_inferior <- q1 - 1.5 * rango_intercuartilico

limite_superior <- q3 + 1.5 * rango_intercuartilico

cat("\n--- LIMITES DEL RANGO INTERCUARTILICO ---\n")

print(
  data.frame(
    Q1 = q1,
    Q3 = q3,
    Rango_IQR = rango_intercuartilico,
    Limite_inferior = limite_inferior,
    Limite_superior = limite_superior
  )
)


# Identificar los meses que presentan valores atipicos.

meses_atipicos <- subset(
  entrenamiento,
  unidades < limite_inferior | unidades > limite_superior,
  select = c(mes, unidades)
)

cat("\n--- MESES IDENTIFICADOS COMO ATIPICOS ---\n")

print(meses_atipicos, row.names = FALSE)


# Construir los datos del boxplot con los mismos limites IQR.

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


# Funcion para generar el boxplot de valores atipicos.

graficar_valores_atipicos <- function() {
  
  bxp(
    list(
      stats = estadisticas_boxplot,
      n = length(datos_boxplot),
      conf = matrix(
        c(NA_real_, NA_real_),
        ncol = 1
      ),
      out = valores_atipicos,
      group = rep(1, length(valores_atipicos)),
      names = "Entrenamiento"
    ),
    col = "lightblue",
    ylab = "Bicicletas vendidas",
    main = "Valores atipicos en las ventas mensuales de bicicletas",
    pch = 19,
    cex = 1.1
  )
}


# Exportar el boxplot.

png(
  filename = file.path(
    "resultados", "figuras", "valores_atipicos.png"
  ),
  width = 1400,
  height = 1000,
  res = 180
)

graficar_valores_atipicos()

dev.off()

# Mostrar el boxplot en RStudio.

graficar_valores_atipicos()

cat("\nGrafico de valores atipicos exportado correctamente.\n")


# Revisar las lineas de pedido detras de los meses atipicos.

seleccion <- es_bicicleta & mes_orden %in% meses_atipicos$mes

detalle_atipicos <- data.frame(
  mes = mes_orden[seleccion],
  fecha = fecha_orden[seleccion],
  pedido = datos$numero_orden[seleccion],
  unidades = cantidad_original[seleccion]
)


# Resumir unidades, lineas, pedidos y dias con ventas.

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

cat("\n--- DETALLE DE LOS MESES ATIPICOS ---\n")

print(resumen_atipicos, row.names = FALSE)


# Examinar los cinco dias con mayor cantidad de unidades
# vendidas durante diciembre de 2021.

if ("2021-12" %in% detalle_atipicos$mes) {
  
  ventas_diarias_diciembre <- aggregate(
    unidades ~ fecha,
    data = subset(
      detalle_atipicos,
      mes == "2021-12"
    ),
    FUN = sum
  )
  
  ventas_diarias_diciembre <- ventas_diarias_diciembre[
    order(
      ventas_diarias_diciembre$unidades,
      decreasing = TRUE
    ),
  ]
  
  cat("\n--- CINCO DIAS CON MAYORES VENTAS EN DICIEMBRE ---\n")
  
  print(head(ventas_diarias_diciembre, 5))
}

# Interpretacion:
# Los valores identificados como atipicos corresponden a meses
# con actividad comercial y cantidades validas.
# Por lo tanto, se conservan en el conjunto de datos.


# ============================================================
# PASO 11: PREPARACION DE PREDICTORES Y CORRELACION
# ============================================================

# Crear las variables predictoras.

datos_modelo <- serie_ordenada

datos_modelo$indice_mes <- seq_len(nrow(datos_modelo))

datos_modelo$unidades_mes_anterior <- c(
  NA,
  head(datos_modelo$unidades, -1)
)

cat("\n--- PRIMERAS OBSERVACIONES DEL MODELO ---\n")

print(
  head(
    datos_modelo[
      c(
        "mes",
        "unidades",
        "indice_mes",
        "unidades_mes_anterior"
      )
    ]
  )
)


# Aplicar la division temporal a la tabla de modelado.

entrenamiento_modelo <- datos_modelo[
  indices_entrenamiento,
]

prueba_modelo <- datos_modelo[
  -indices_entrenamiento,
]


# Eliminar el primer mes del entrenamiento porque no tiene rezago.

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
    c(
      "mes",
      "unidades",
      "unidades_mes_anterior"
    )
  ]
)


# Calcular la correlacion de Pearson entre las variables.
# Se utilizan unicamente las observaciones del entrenamiento.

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

cat("\n--- MATRIZ DE CORRELACION DE PEARSON ---\n")

print(round(matriz_correlacion, 3))

cat(
  "\nInterpretacion: las unidades vendidas presentan una asociacion ",
  "positiva con el indice mensual y con las unidades del mes anterior.\n"
)

cat(
  "Tambien existe una correlacion elevada entre los dos predictores, ",
  "por lo que esta relacion debe considerarse al interpretar los modelos.\n"
)


# ============================================================
# FIN DEL ANALISIS EXPLORATORIO
# ============================================================

cat("\nAnalisis exploratorio y preparacion de datos finalizados.\n")
