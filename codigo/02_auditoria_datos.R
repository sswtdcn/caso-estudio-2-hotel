# Proyecto integrador: cancelaciones tardías e inasistencias hoteleras.
# Etapa 02: auditoría estructural y elegibilidad retrospectiva.
# Ejecutar desde la raíz del proyecto RStudio. Solo requiere R base.
# No ajusta modelos, no imputa, no elimina duplicados y no realiza EDA predictivo.
# Antecedente: Grupo 8, Trabajo R Est.R, etapas 2 y 3 (revisión y reimplementación).

comprobar <- function(condicion, mensaje) {
  if (!isTRUE(condicion)) stop(mensaje, call. = FALSE)
}

# Función reutilizable para la siguiente etapa. Los metadatos no son predictores.
preparar_cohorte_hotel <- function() {
  comprobar(file.exists("Proyecto_Hotel_Corregido.Rproj"),
            "Abre el archivo .Rproj y ejecuta desde la raíz del proyecto.")
  comprobar(file.exists("codigo/01_configuracion.R"), "Falta 01_configuracion.R.")
  entorno <- new.env(parent = baseenv())
  source("codigo/01_configuracion.R", local = entorno, encoding = "UTF-8")
  cfg <- entorno$config
  comprobar(file.exists(cfg$ruta_datos), "Falta el CSV original.")
  comprobar(file.info(cfg$ruta_datos)$size == cfg$bytes_esperados,
            "El tamaño del CSV no coincide con la copia aprobada.")
  comprobar(identical(unname(tools::md5sum(cfg$ruta_datos)), cfg$md5_esperado),
            "La huella MD5 del CSV no coincide. No modifiques la fuente.")
  comprobar(cfg$respuesta == "is_canceled" && cfg$clase_positiva == 1L &&
              cfg$anticipacion_minima_dias == 1L,
            "La configuración no coincide con la propuesta aprobada.")

  # Tipos explícitos para no inferir categorías ni niveles a partir del test.
  nominales <- c("hotel", "arrival_date_month", "meal", "country",
                 "market_segment", "distribution_channel", "reserved_room_type",
                 "assigned_room_type", "deposit_type", "agent", "company",
                 "customer_type", "reservation_status")
  clases <- ifelse(cfg$columnas_esperadas %in% c(nominales, "reservation_status_date"),
                   "character", "numeric")
  datos <- utils::read.csv(cfg$ruta_datos, na.strings = c("", "NA", "NULL"),
                           colClasses = clases, check.names = FALSE,
                           stringsAsFactors = FALSE, fill = FALSE)
  comprobar(identical(names(datos), cfg$columnas_esperadas),
            "Cabecera distinta de la documentada.")
  comprobar(nrow(datos) == cfg$filas_documentadas, "Número de filas inesperado.")
  comprobar(all(vapply(datos[clases == "numeric"], function(x) {
    all(is.na(x) | is.finite(x))
  }, logical(1))), "Se detectaron valores numéricos no finitos.")
  conteos <- setdiff(names(datos)[clases == "numeric"], "adr")
  comprobar(all(vapply(datos[conteos], function(x) {
    all(is.na(x) | (x >= 0 & x == floor(x)))
  }, logical(1))), "Se detectaron conteos o códigos numéricos inválidos.")
  comprobar(!anyNA(datos$is_canceled) && all(datos$is_canceled %in% c(0, 1)),
            "La respuesta debe contener únicamente 0 y 1, sin ausencias.")
  comprobar(!anyNA(datos$is_repeated_guest) && all(datos$is_repeated_guest %in% c(0, 1)),
            "Indicador de huésped recurrente inválido.")
  comprobar(!anyNA(datos$reservation_status) &&
              all(datos$reservation_status %in% c("Canceled", "No-Show", "Check-Out")),
            "Se detectaron estados finales desconocidos o faltantes.")
  comprobar(all(datos$is_canceled == as.integer(datos$reservation_status %in%
                                                 c("Canceled", "No-Show"))),
            "Inconsistencia entre la etiqueta y el estado final.")
  comprobar(!anyNA(datos$hotel) && all(datos$hotel %in% c("City Hotel", "Resort Hotel")),
            "Categoría de hotel no reconocida.")
  comprobar(!anyNA(datos$lead_time), "Faltan anticipaciones de reserva.")

  # Reconstrucción de fechas sin depender del idioma del sistema operativo.
  mes <- match(datos$arrival_date_month, month.name)
  comprobar(!anyNA(mes) && !anyNA(datos$arrival_date_year) &&
              !anyNA(datos$arrival_date_day_of_month), "Calendario de llegada incompleto.")
  texto_llegada <- sprintf("%04d-%02d-%02d", as.integer(datos$arrival_date_year),
                           mes, as.integer(datos$arrival_date_day_of_month))
  llegada <- as.Date(texto_llegada, format = "%Y-%m-%d")
  final <- as.Date(datos$reservation_status_date, format = "%Y-%m-%d")
  comprobar(!anyNA(llegada) && !anyNA(final), "Existen fechas inválidas o faltantes.")
  comprobar(all(format(llegada, "%Y-%m-%d") == texto_llegada) &&
              all(format(final, "%Y-%m-%d") == datos$reservation_status_date),
            "Alguna fecha no coincide con su representación original.")
  corte <- llegada - 1L
  registro_aprox <- llegada - datos$lead_time
  comprobar(all(final >= registro_aprox), "Estado final anterior al registro aproximado.")

  # Regla aprobada: aproximación retrospectiva, no consulta futura en producción.
  anticipacion_ok <- datos$lead_time >= cfg$anticipacion_minima_dias
  elegible <- anticipacion_ok & final >= llegada
  motivo <- ifelse(!anticipacion_ok, "Anticipacion insuficiente",
                   ifelse(final < llegada, "Estado final anterior a llegada", "Elegible"))
  comprobar(all(registro_aprox[elegible] <= corte[elegible]) &&
              all(final[elegible] > corte[elegible]), "Fallo de coherencia temporal.")

  # Lista conservadora del README aprobado. Sin selección por desempeño.
  candidatos <- c("hotel", "lead_time", "arrival_date_month", "adults", "children",
                  "babies", "meal", "market_segment", "distribution_channel",
                  "is_repeated_guest", "reserved_room_type", "customer_type")
  reservados <- c("stays_in_weekend_nights", "stays_in_week_nights", "country",
                  "previous_cancellations", "previous_bookings_not_canceled",
                  "assigned_room_type", "deposit_type", "agent", "company",
                  "days_in_waiting_list", "total_of_special_requests")
  excluidos <- c("booking_changes", "adr", "required_car_parking_spaces",
                  "reservation_status", "reservation_status_date")
  temporales <- c("arrival_date_year", "arrival_date_week_number", "arrival_date_day_of_month")
  grupos <- c(candidatos, reservados, excluidos, temporales, cfg$respuesta)
  comprobar(!anyDuplicated(grupos) && setequal(grupos, names(datos)),
            "Los roles del diccionario no cubren exactamente las 32 variables.")
  roles <- setNames(rep("", ncol(datos)), names(datos))
  roles[candidatos] <- "Candidato"
  roles[reservados] <- "Reservado (no predictor inicial)"
  roles[excluidos] <- "Excluido como predictor"
  roles[temporales] <- "Metadato temporal"
  roles[cfg$respuesta] <- "Respuesta"

  # Se conserva la fila original como clave técnica, no como ID de reserva.
  # La fecha final es una aproximación conservadora de maduración de etiqueta.
  metadatos <- data.frame(id_fila = seq_len(nrow(datos)), fecha_llegada = llegada,
                          fecha_corte = corte, fecha_registro_aprox = registro_aprox,
                          fecha_maduracion = final, elegible = elegible,
                          motivo_elegibilidad = motivo, stringsAsFactors = FALSE)
  cohorte <- list(
    predictores = datos[elegible, candidatos, drop = FALSE],
    respuesta = datos$is_canceled[elegible],
    metadatos = metadatos[elegible, , drop = FALSE],
    candidatos = candidatos
  )
  comprobar(identical(names(cohorte$predictores), candidatos), "Lista de predictores incorrecta.")
  comprobar(nrow(cohorte$predictores) == length(cohorte$respuesta) &&
              nrow(cohorte$metadatos) == length(cohorte$respuesta), "Desalineación de la cohorte.")
  # No se escribe ninguna tabla por fila ni se separa todavía el test.
  list(config = cfg, datos = datos, metadatos = metadatos, elegible = elegible,
       roles = roles, nominales = nominales, cohorte = cohorte)
}

# Solo reproduce los controles globales ya documentados en DATASET_README.md.
# No usar estos resultados para optimizar la selección ni las fechas de partición.
ejecutar_auditoria_hotel <- function() {
  obj <- preparar_cohorte_hotel()
  d <- obj$datos
  e <- obj$elegible
  meta <- obj$metadatos
  n <- nrow(d)
  ne <- sum(e)
  faltantes <- colSums(is.na(d))
  esperados_na <- setNames(rep(0L, ncol(d)), names(d))
  esperados_na[c("company", "agent", "country", "children")] <- c(112593L, 16340L, 488L, 4L)
  comprobar(all(faltantes == esperados_na), "Los faltantes no coinciden con el README aprobado.")
  comprobar(ne == 70908L && sum(d$is_canceled[e]) == 1657L &&
              sum(d$is_canceled) == 44224L, "Conteos de elegibilidad o respuesta inesperados.")
  comprobar(sum(d$lead_time < 1L) == 6345L &&
              sum(d$lead_time >= 1L & meta$fecha_maduracion < meta$fecha_llegada) == 42137L,
            "Los motivos de exclusión difieren del README.")
  estados <- c("Canceled", "No-Show", "Check-Out")
  tabla_estados <- data.frame(estado = estados, clase = c(1L, 1L, 0L),
    original = vapply(estados, function(s) sum(d$reservation_status == s), integer(1)),
    elegible = vapply(estados, function(s) sum(d$reservation_status[e] == s), integer(1)))
  comprobar(all(tabla_estados$original == c(43017, 1207, 75166)) &&
              all(tabla_estados$elegible == c(564, 1093, 69251)), "Conteos de estados inesperados.")

  tipos <- ifelse(names(d) %in% obj$nominales, "Nominal",
                  ifelse(names(d) == "reservation_status_date", "Fecha",
                    ifelse(names(d) %in% c("is_canceled", "is_repeated_guest"), "Binaria",
                      ifelse(names(d) == "adr", "Real", "Entero"))))
  tabla_variables <- data.frame(variable = names(d), tipo_conceptual = tipos,
    tipo_lectura_R = vapply(d, function(x) class(x)[1L], character(1)),
    rol = unname(obj$roles[names(d)]), row.names = NULL)
  tabla_faltantes <- data.frame(variable = names(d), faltantes = as.integer(faltantes),
                                porcentaje = 100 * as.integer(faltantes) / n)
  tabla_elegibilidad <- data.frame(paso = c("Base original", "Anticipacion insuficiente",
    "Estado final anterior a llegada entre restantes", "Elegibles"),
    registros = c(n, sum(d$lead_time < 1L),
                   sum(d$lead_time >= 1L & meta$fecha_maduracion < meta$fecha_llegada), ne))
  tabla_respuesta <- data.frame(base = c("Original", "Elegible preliminar"),
    total = c(n, ne), positivos = c(sum(d$is_canceled), sum(d$is_canceled[e])))
  tabla_respuesta$negativos <- tabla_respuesta$total - tabla_respuesta$positivos
  tabla_respuesta$prevalencia_pct <- 100 * tabla_respuesta$positivos / tabla_respuesta$total

  dup <- sum(duplicated(d))
  en_grupos <- sum(duplicated(d) | duplicated(d, fromLast = TRUE))
  dup_e <- sum(duplicated(d[e, , drop = FALSE]))
  comprobar(dup == 31994L && en_grupos == 40165L && dup_e == 11740L,
            "Los registros idénticos difieren del README aprobado.")
  tabla_duplicados <- data.frame(control = c("Filas adicionales identicas - original",
    "Filas pertenecientes a grupos identicos - original", "Filas adicionales identicas - elegibles"),
    cantidad = c(dup, en_grupos, dup_e), denominador = c(n, n, ne),
    decision = "Conservar; sin ID de reserva no se confirma duplicacion tecnica")
  ocupacion <- rowSums(d[c("adults", "children", "babies")], na.rm = FALSE)
  noches <- d$stays_in_weekend_nights + d$stays_in_week_nights
  cero_ocupantes <- sum(ocupacion == 0, na.rm = TRUE)
  cero_noches <- sum(noches == 0, na.rm = TRUE)
  comprobar(cero_ocupantes == 180L && cero_noches == 715L &&
              isTRUE(all.equal(min(d$adr), -6.38)) && max(d$adr) == 5400 && max(d$adults) == 55,
            "Las anomalías documentadas no coinciden.")
  tabla_anomalias <- data.frame(control = c("Cero ocupantes (conteos completos)",
    "Cero noches", "ADR minimo", "ADR maximo", "Adultos maximo"),
    valor = c(cero_ocupantes, cero_noches, min(d$adr), max(d$adr), max(d$adults)),
    unidad = c("filas", "filas", "importe por noche", "importe por noche", "personas"),
    decision = "Registrar; no excluir automaticamente")
  tabla_fechas <- data.frame(campo = c("Llegada prevista", "Estado final"),
    minima = as.character(c(min(meta$fecha_llegada), min(meta$fecha_maduracion))),
    maxima = as.character(c(max(meta$fecha_llegada), max(meta$fecha_maduracion))))

  # Salidas agregadas; no se guardan registros individuales ni un test sin reservar.
  carpeta <- file.path(obj$config$ruta_resultados, "auditoria")
  if (!dir.exists(carpeta)) dir.create(carpeta, recursive = TRUE)
  comprobar(dir.exists(carpeta), "No se pudo crear resultados/auditoria.")
  tablas <- list("01_variables" = tabla_variables, "02_faltantes" = tabla_faltantes,
    "03_elegibilidad" = tabla_elegibilidad, "04_respuesta" = tabla_respuesta,
    "05_estados" = tabla_estados, "06_duplicados" = tabla_duplicados,
    "07_anomalias" = tabla_anomalias, "08_fechas" = tabla_fechas)
  for (nombre in names(tablas)) {
    utils::write.csv(tablas[[nombre]], file.path(carpeta, paste0(nombre, ".csv")),
                     row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  }
  writeLines(c("AUDITORIA ESTRUCTURAL - ETAPA 02", paste("R:", R.version.string),
    paste("MD5:", obj$config$md5_esperado),
    paste("Filas originales:", n), paste("Columnas originales:", ncol(d)),
    paste("Elegibles:", ne), paste("Positivos elegibles:", sum(d$is_canceled[e])),
    paste("Predictores candidatos:", length(obj$cohorte$candidatos)),
    "Controles de estructura, fechas, etiquetas y conteos: OK.",
    "CSV original intacto. No se imputaron datos ni eliminaron duplicados.",
    "Elegibilidad retrospectiva: el estado final aproxima actividad al corte.",
    "Fecha de maduracion conservadora: fecha del estado final.",
    "La base completa ya fue inspeccionada en la documentacion y trabajo previo.",
    "Los resumenes globales reproducen controles conocidos, no guian la seleccion.",
    "No hay test reservado todavia; no se han ajustado modelos.",
    "Pendiente: particion temporal y EDA restringido a desarrollo.",
    "Pendiente: autorizacion academica y disponibilidad individual de predictores.",
    "", capture.output(utils::sessionInfo())),
    file.path(carpeta, "09_registro_auditoria.txt"))
  cat("[OK] CSV original:", n, "filas y", ncol(d), "columnas.\n")
  cat("[OK] Etiquetas y fechas coherentes.\n")
  cat("[OK] Elegibles:", ne, "| Positivos:", sum(d$is_canceled[e]),
      "| Negativos:", sum(d$is_canceled[e] == 0), "\n")
  cat(sprintf("[OK] Prevalencia elegible: %.2f %%\n", 100 * mean(d$is_canceled[e])))
  cat("[OK] Predictores candidatos:", length(obj$cohorte$candidatos), "\n")
  cat("[OK] Resultados guardados en", carpeta, "\n")
  cat("AUDITORIA COMPLETADA. Pendiente particion temporal.\n")
  invisible(tablas)
}

# Punto de entrada de esta etapa.
ejecutar_auditoria_hotel()
