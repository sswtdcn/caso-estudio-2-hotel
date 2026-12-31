# Proyecto integrador: cancelaciones tardías e inasistencias hoteleras.
# Etapa 03: partición temporal, folds comunes y reserva del test.
# R base. Ejecutar desde la raíz del .Rproj. No ajusta modelos.
# Antecedente: Grupo 8, Trabajo R Est.R, etapas 5 y 7.
# No modificar los cortes a partir de métricas del test.

# Fechas de corte (instante de predicción), no fechas de llegada.
# Intervalos cerrados a la izquierda y abiertos a la derecha.
fechas_particion_hotel <- list(
  inicios_folds = as.Date(c("2015-11-01", "2016-01-01", "2016-04-01", "2016-07-01")),
  fines_folds = as.Date(c("2016-01-01", "2016-04-01", "2016-07-01", "2016-09-01")),
  inicio_calibracion = as.Date("2016-10-01"),
  fin_calibracion = as.Date("2016-12-01"),
  inicio_politica = as.Date("2017-01-01"),
  fin_politica = as.Date("2017-03-01"),
  inicio_test = as.Date("2017-04-01")
)

ejecutar_particion_hotel <- function(fechas = fechas_particion_hotel) {
  verificar <- function(ok, mensaje) {
    if (!isTRUE(ok)) stop(mensaje, call. = FALSE)
  }
  verificar(file.exists("Proyecto_Hotel_Corregido.Rproj"), "Abre el proyecto .Rproj primero.")
  verificar(file.exists("codigo/02_auditoria_datos.R"), "Falta el script de auditoría 02.")
  # El script 02 ejecuta sus controles documentales al cargarse. Se mantiene intacto.
  entorno <- new.env(parent = globalenv())
  source("codigo/02_auditoria_datos.R", local = entorno, encoding = "UTF-8")
  obj <- entorno$preparar_cohorte_hotel()
  cfg <- obj$config
  coh <- obj$cohorte
  meta <- coh$metadatos
  corte <- meta$fecha_corte
  mad <- meta$fecha_maduracion
  verificar(!anyNA(corte) && !anyNA(mad) && !anyDuplicated(meta$id_fila),
            "Metadatos incompletos o identificadores repetidos.")
  verificar(length(fechas$inicios_folds) == length(fechas$fines_folds) &&
              length(fechas$inicios_folds) >= 2L &&
              all(fechas$inicios_folds < fechas$fines_folds) &&
              all(head(fechas$fines_folds, -1L) == tail(fechas$inicios_folds, -1L)) &&
              max(fechas$fines_folds) < fechas$inicio_calibracion &&
              fechas$inicio_calibracion < fechas$fin_calibracion &&
              fechas$fin_calibracion < fechas$inicio_politica &&
              fechas$inicio_politica < fechas$fin_politica &&
              fechas$fin_politica < fechas$inicio_test, "Calendario incoherente.")
  # El test se reserva solo mediante el corte temporal y la elegibilidad aprobada.
  # No se calcula su prevalencia, distribución de predictores ni desempeño.
  idx_test <- which(corte >= fechas$inicio_test)
  idx_dev <- which(corte < fechas$inicio_test)
  verificar(length(idx_test) > 0L && length(idx_dev) > 0L, "Partición vacía.")
  verificar(length(intersect(idx_test, idx_dev)) == 0L &&
              length(idx_test) + length(idx_dev) == nrow(meta), "Partición incompleta.")
  verificar(max(corte[idx_dev]) < min(corte[idx_test]), "Solapamiento temporal con test.")
  # Desde aquí solo se consultan las etiquetas de desarrollo, no las del test.
  idx_dev <- idx_dev[order(corte[idx_dev], meta$id_fila[idx_dev])]
  d <- list(predictores = coh$predictores[idx_dev, , drop = FALSE],
            respuesta = coh$respuesta[idx_dev],
            metadatos = meta[idx_dev, , drop = FALSE])
  cd <- d$metadatos$fecha_corte
  md <- d$metadatos$fecha_maduracion
  yd <- d$respuesta
  # Índices relativos a d: se congelan y son comunes para todos los modelos.
  ajuste <- which(cd < fechas$inicio_calibracion & md < fechas$inicio_calibracion)
  cal_candidatos <- which(cd >= fechas$inicio_calibracion & cd < fechas$fin_calibracion)
  calibracion <- cal_candidatos[md[cal_candidatos] < fechas$inicio_politica]
  pol_candidatos <- which(cd >= fechas$inicio_politica & cd < fechas$fin_politica)
  politica <- pol_candidatos[md[pol_candidatos] < fechas$inicio_test]
  pendientes_cal <- setdiff(cal_candidatos, calibracion)
  pendientes_pol <- setdiff(pol_candidatos, politica)
  # La evaluación de calibración/política usa solamente desenlaces conocidos
  # al siguiente hito. Los pendientes no se etiquetan como negativos.
  # Se registra el posible sesgo por maduración diferencial.
  ambos <- function(i) length(i) > 0L && all(c(0, 1) %in% yd[i])
  for (i in list(ajuste, calibracion, politica)) {
    verificar(ambos(i), "Un bloque de desarrollo no contiene ambas clases.")
  }
  verificar(max(md[ajuste]) < fechas$inicio_calibracion &&
              max(md[calibracion]) < fechas$inicio_politica &&
              max(md[politica]) < fechas$inicio_test, "Etiquetas futuras en un bloque.")
  usados <- c(ajuste, calibracion, politica)
  verificar(!anyDuplicated(usados), "Bloques de desarrollo superpuestos.")
  verificar(max(cd[ajuste]) < min(cd[calibracion]) &&
              max(cd[calibracion]) < min(cd[politica]), "Orden de bloques inválido.")

  folds <- vector("list", length(fechas$inicios_folds))
  names(folds) <- paste0("Fold_", seq_along(folds))
  tabla_folds <- vector("list", length(folds))
  for (k in seq_along(folds)) {
    inicio <- fechas$inicios_folds[k]
    fin <- fechas$fines_folds[k]
    candidatos <- which(cd < inicio)
    tr <- candidatos[md[candidatos] < inicio]
    va <- which(cd >= inicio & cd < fin)
    verificar(ambos(tr) && ambos(va), paste("Faltan clases en", names(folds)[k]))
    verificar(!length(intersect(tr, va)) && max(cd[tr]) < min(cd[va]) &&
                max(md[tr]) < inicio, paste("Fuga temporal en", names(folds)[k]))
    # Las etiquetas de validación se usan para selección solo antes de calibrar.
    # No recortar el fold según sus desenlaces; detenerse si no ha madurado entero.
    verificar(all(md[va] < fechas$inicio_calibracion),
              paste("Validación no completamente madura antes de calibrar:", names(folds)[k]))
    verificar(all(c(tr, va) %in% ajuste), "Fold fuera del bloque de ajuste.")
    folds[[k]] <- list(entrenamiento = tr, validacion = va,
                       inicio_validacion = inicio, fin_validacion_exclusivo = fin)
    tabla_folds[[k]] <- data.frame(fold = names(folds)[k],
      inicio_validacion = as.character(inicio), fin_validacion_exclusivo = as.character(fin),
      n_entrenamiento = length(tr), positivos_entrenamiento = sum(yd[tr] == 1),
      n_validacion = length(va), positivos_validacion = sum(yd[va] == 1),
      purgados_por_maduracion = length(candidatos) - length(tr),
      ultima_etiqueta_entrenamiento = as.character(max(md[tr])))
  }
  verificar(!anyDuplicated(unlist(lapply(folds, function(f) f$validacion))),
            "Ventanas de validación superpuestas.")
  tabla_folds <- do.call(rbind, tabla_folds)
  tabla_folds$prevalencia_validacion_pct <- 100 * tabla_folds$positivos_validacion / tabla_folds$n_validacion
  no_usados <- setdiff(seq_along(yd), usados)
  resumen <- data.frame(bloque = c("Ajuste final previo a calibracion", "Calibracion",
    "Validacion politica y seleccion", "Desarrollo no usado (brechas y maduracion)", "Test reservado"),
    n = c(length(ajuste), length(calibracion), length(politica), length(no_usados), length(idx_test)),
    positivos = c(sum(yd[ajuste] == 1), sum(yd[calibracion] == 1), sum(yd[politica] == 1), NA, NA))
  resumen$prevalencia_pct <- 100 * resumen$positivos / resumen$n
  verificar(sum(resumen$n) == nrow(meta), "Conteos de partición inconsistentes.")
  maduracion <- data.frame(bloque = c("Ajuste antes de calibracion", "Calibracion", "Politica"),
    candidatos = c(sum(cd < fechas$inicio_calibracion), length(cal_candidatos), length(pol_candidatos)),
    maduros = c(length(ajuste), length(calibracion), length(politica)))
  maduracion$pendientes <- maduracion$candidatos - maduracion$maduros

  # Guardar solo los registros utilizados en desarrollo. Reindexar los folds y
  # bloques para que sus índices correspondan exactamente a desarrollo.rds.
  conservar <- sort(usados)
  mapa <- integer(length(yd)); mapa[conservar] <- seq_along(conservar)
  desarrollo <- list(predictores = d$predictores[conservar, , drop = FALSE],
    respuesta = yd[conservar], metadatos = d$metadatos[conservar, , drop = FALSE],
    candidatos = coh$candidatos)
  for (k in seq_along(folds)) {
    folds[[k]]$entrenamiento <- mapa[folds[[k]]$entrenamiento]
    folds[[k]]$validacion <- mapa[folds[[k]]$validacion]
  }
  bloques <- list(ajuste = mapa[ajuste], calibracion = mapa[calibracion], politica = mapa[politica])
  verificar(all(unlist(bloques) > 0L) && !anyDuplicated(unlist(bloques)), "Error de reindexación.")
  verificar(all(vapply(folds, function(f) all(c(f$entrenamiento, f$validacion) %in% bloques$ajuste), logical(1))),
            "Fold reindexado fuera de ajuste.")
  ids_test <- sort(meta$id_fila[idx_test])
  verificar(!length(intersect(desarrollo$metadatos$id_fila, ids_test)), "IDs de test en desarrollo.")
  verificar(identical(names(desarrollo$predictores), coh$candidatos), "Predictores alterados.")
  carpeta <- file.path(cfg$ruta_resultados, "particion")
  if (!dir.exists(carpeta)) dir.create(carpeta, recursive = TRUE)
  verificar(dir.exists(carpeta), "No se pudo crear la carpeta de partición.")
  saveRDS(list(datos = desarrollo, bloques = bloques, folds = folds, fechas = fechas,
               md5_csv = cfg$md5_esperado, semilla = cfg$semilla),
          file.path(carpeta, "desarrollo.rds"))
  # El manifiesto no contiene predictores ni respuestas del test.
  saveRDS(list(id_fila = ids_test, inicio_test = fechas$inicio_test,
               md5_csv = cfg$md5_esperado), file.path(carpeta, "manifiesto_test.rds"))
  utils::write.csv(resumen, file.path(carpeta, "01_resumen_particion.csv"), row.names = FALSE, na = "NA")
  utils::write.csv(tabla_folds, file.path(carpeta, "02_folds_temporales.csv"), row.names = FALSE)
  utils::write.csv(maduracion, file.path(carpeta, "03_control_maduracion.csv"), row.names = FALSE)
  writeLines(c("PARTICION TEMPORAL - ETAPA 03", paste("CSV MD5:", cfg$md5_esperado),
    paste("Inicio del test (fecha de corte):", fechas$inicio_test),
    "Cortes calendarios propuestos antes de ajustar modelos; no seleccionados por metricas de test.",
    "Ajuste: solo etiquetas maduras antes del inicio de calibracion.",
    "Calibracion: octubre-noviembre 2016; etiquetas maduras antes de politica.",
    "Politica: enero-febrero 2017; etiquetas maduras antes de test.",
    "Los intervalos entre bloques permiten maduracion; no se usan para elegir la politica.",
    "Conservar el modelo base ajustado antes de calibracion; no reajustar despues sin nueva calibracion.",
    "Test: solo IDs reservados. No se exportan sus etiquetas ni metricas.",
    "El CSV y el trabajo previo ya eran conocidos; no constituye test externo completamente ciego.",
    "Elegibilidad retrospectiva y dependencia residual: limitaciones documentadas.",
    "Pendientes de maduracion excluidos de seleccion, no reclasificados; posible sesgo.",
    "No hay imputacion, escalamiento, reequilibrio ni entrenamiento en esta etapa.",
    "EDA siguiente: usar exclusivamente bloques$ajuste, no calibracion, politica ni test.",
    "Controles de orden, maduracion, clases de desarrollo e IDs: OK.", "", capture.output(utils::sessionInfo())),
    file.path(carpeta, "04_registro_particion.txt"))
  cat("\n[OK] Particion temporal sin solapamiento de IDs ni fechas.\n")
  cat("[OK] Desarrollo anterior al test:", length(idx_dev), "| Test reservado:", length(idx_test), "\n")
  cat("[OK] Ajuste:", length(ajuste), "| Calibracion:", length(calibracion), "| Politica:", length(politica), "\n")
  cat("[OK] Folds temporales:", length(folds), "| Pendientes politica:", length(pendientes_pol), "\n")
  print(tabla_folds[, c("fold", "n_entrenamiento", "n_validacion", "positivos_validacion", "purgados_por_maduracion")], row.names = FALSE)
  cat("[OK] Archivos guardados en", carpeta, "\n")
  cat("PARTICION COMPLETADA. Test reservado. Pendiente EDA.\n")
  invisible(resumen)
}

ejecutar_particion_hotel()
