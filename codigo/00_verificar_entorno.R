# Verificación inicial del entorno. Solo requiere R base.
# Desde la consola de RStudio: source("codigo/00_verificar_entorno.R", encoding = "UTF-8")

verificar_entorno <- function() {
  if (!file.exists("Proyecto_Hotel_Corregido.Rproj")) {
    stop("Abre Proyecto_Hotel_Corregido.Rproj y ejecuta desde su carpeta raíz.",
         call. = FALSE)
  }
  ruta_config <- file.path("codigo", "01_configuracion.R")
  if (!file.exists(ruta_config)) {
    stop("Falta codigo/01_configuracion.R. Revisa la extracción del ZIP.", call. = FALSE)
  }
  entorno <- new.env(parent = baseenv())
  source(ruta_config, local = entorno, encoding = "UTF-8")
  cfg <- entorno$config

  cat("Raíz del proyecto:", normalizePath(".", winslash = "/"), "\n")
  cat("Versión de R:", R.version.string, "\n")
  if (!file.exists(cfg$ruta_datos)) {
    stop("Falta datos/hotel_bookings.csv. No cambies la ruta del script.", call. = FALSE)
  }
  if (!isTRUE(file.info(cfg$ruta_datos)$size == cfg$bytes_esperados)) {
    stop("El tamaño del CSV no coincide con la copia documentada.", call. = FALSE)
  }
  md5 <- unname(tools::md5sum(cfg$ruta_datos))
  if (!identical(md5, cfg$md5_esperado)) {
    stop("La huella MD5 del CSV no coincide. Conserva el original sin editar.", call. = FALSE)
  }
  # Solo se lee la cabecera: no se exploran etiquetas ni el futuro test.
  cabecera <- names(utils::read.csv(cfg$ruta_datos, nrows = 0,
                                  check.names = FALSE, stringsAsFactors = FALSE))
  if (!identical(cabecera, cfg$columnas_esperadas)) {
    stop("Los nombres u orden de columnas no coinciden con el diccionario.", call. = FALSE)
  }
  for (carpeta in c(cfg$ruta_resultados, cfg$ruta_figuras)) {
    if (!dir.exists(carpeta)) dir.create(carpeta, recursive = TRUE)
    if (!dir.exists(carpeta)) stop("No se pudo crear: ", carpeta, call. = FALSE)
  }
  ruta_log <- file.path(cfg$ruta_resultados, "entorno_R.txt")
  writeLines(c("Verificación inicial del entorno",
               paste("Fecha:", Sys.time()),
               paste("R:", R.version.string),
               paste("CSV:", cfg$ruta_datos),
               paste("MD5:", md5),
               paste("Columnas verificadas:", length(cabecera)),
               paste("Semilla propuesta:", cfg$semilla),
               "No se han entrenado modelos ni abierto el test.",
               "", capture.output(utils::sessionInfo())),
             con = ruta_log, useBytes = TRUE)
  cat("[OK] CSV original: tamaño y huella MD5 coinciden.\n")
  cat("[OK] Cabecera:", length(cabecera), "columnas verificadas.\n")
  cat("[OK] Carpetas de trabajo disponibles.\n")
  cat("[OK] Registro guardado en", ruta_log, "\n")
  cat("ENTORNO PREPARADO. No se han ajustado modelos.\n")
  invisible(TRUE)
}

verificar_entorno()
