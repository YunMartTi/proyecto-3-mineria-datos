cargar_datos <- function(ruta = file.path("datos", "data_process.csv")) {
  if (!file.exists(ruta)) {
    stop("Coloca data_process.csv en la carpeta datos/ del proyecto.", call. = FALSE)
  }

  read.csv(ruta, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
}
