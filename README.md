# Proyecto 3 de Minería de Datos

Pronóstico de ventas mensuales de bicicletas para apoyar la planificación de inventario de **Grupo Innova S.A.** El proyecto usa datos de AdventureWorks preparados en el Lab 4 y se desarrolla en RStudio.

## Preparar el proyecto

1. Clona el repositorio y abre [proyecto-3-mineria-datos.Rproj](proyecto-3-mineria-datos.Rproj) en RStudio.
2. Coloca estos dos archivos en la carpeta `datos/`. Cada integrante debe usar la misma versión.

   | Archivo | Origen y uso |
   | --- | --- |
   | `data_process.csv` | Salida del Lab 4. Contiene los datos procesados por línea de pedido. |
   | `fact_sales.csv` | Archivo original de AdventureWorks. Permite recuperar la cantidad vendida en unidades. |

Los CSV se guardan localmente y están excluidos de Git.

## Reproducir el análisis

Inicia una sesión limpia en RStudio. Desde la consola del proyecto, ejecuta los scripts en este orden:

```r
source("R/01_eda.R")
source("R/02_modelado.R")
source("R/03_evaluacion.R")
```

El análisis genera una serie de **30 meses**, de enero de 2020 a junio de 2022. Con el corte cronológico principal **80/20**, deben quedar **23 meses utilizables para el ajuste** y **6 de prueba**, de enero a junio de 2022. El primer mes del entrenamiento carece de un valor para las ventas del mes anterior.

| Archivo | Qué hace |
| --- | --- |
| [R/01_datos.R](R/01_datos.R) | Define la función que carga el CSV procesado. |
| [R/01_eda.R](R/01_eda.R) | Valida los datos, recupera las unidades, construye la serie mensual y prepara la partición y los predictores. |
| [R/02_modelado.R](R/02_modelado.R) | Compara las fórmulas por validación cronológica y ajusta la regresión lineal final. |
| [R/03_evaluacion.R](R/03_evaluacion.R) | Calcula los pronósticos, el error por mes y las métricas de prueba. |
| [informe.Rmd](informe.Rmd) | Contiene el análisis escrito que se ampliará con los resultados finales. |

## Resultados y trabajo pendiente

La regresión final usa como predictor las bicicletas vendidas el mes anterior. En la prueba principal, obtuvo un **MAE de 196,01 bicicletas** frente a **110,50** de la referencia que repite las ventas del mes anterior. El corte **70/30** se usó como análisis de sensibilidad. Para la comparación final del equipo, usa el corte **80/20**.

- **Modelado.** Ajustar el árbol de regresión con las mismas ventanas cronológicas de entrenamiento y guardar el modelo final.
- **Evaluación.** Comparar el árbol, la regresión y la referencia en los mismos seis meses. Reportar MAE, RMSE y R², y revisar los errores por mes.
- **Entrega.** Integrar las tablas, la interpretación y al menos tres recomendaciones en `informe.Rmd`. Preparar la presentación ejecutiva.

## Generar el informe HTML

Si hace falta, instala el paquete con `install.packages("rmarkdown")`. Abre [informe.Rmd](informe.Rmd) en RStudio y usa **Knit** para generar `informe.html`.
