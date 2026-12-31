# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 04: EDA descriptivo exclusivamente sobre el bloque de ajuste.
# R base; ejecutar desde la raiz del .Rproj. No lee el CSV ni el manifiesto test.
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 4 (reimplementacion).
# No elegir predictores, umbrales, imputaciones ni hiperparametros con este EDA.
# Las decisiones aprendidas se ajustaran dentro de cada fold de entrenamiento.

ejecutar_eda_hotel <- function() {
  verificar <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'), 'Abre primero el proyecto .Rproj.')
  ruta <- 'resultados/particion/desarrollo.rds'
  verificar(file.exists(ruta), 'Falta desarrollo.rds: ejecuta 03_particion_temporal.R.')
  e <- new.env(parent = baseenv())
  source('codigo/01_configuracion.R', local = e, encoding = 'UTF-8')
  cfg <- e$config
  obj <- readRDS(ruta)
  verificar(identical(obj$md5_csv, cfg$md5_esperado), 'Huella de la fuente distinta de la aprobada.')
  verificar(identical(obj$semilla, cfg$semilla), 'Semilla de particion distinta de configuracion.')
  i <- obj$bloques$ajuste
  verificar(length(i) == 38250L && !anyNA(i) && !anyDuplicated(i) &&
              all(i %in% seq_len(nrow(obj$datos$predictores))), 'Indices de ajuste invalidos.')
  verificar(!length(intersect(i, c(obj$bloques$calibracion, obj$bloques$politica))),
            'Solapamiento de ajuste con otros bloques.')
  x <- obj$datos$predictores[i, , drop = FALSE]
  y <- obj$datos$respuesta[i]
  m <- obj$datos$metadatos[i, , drop = FALSE]
  verificar(nrow(x) == length(y) && length(y) == nrow(m) && !anyDuplicated(m$id_fila),
            'Desalineacion de datos.')
  verificar(all(m$fecha_corte < obj$fechas$inicio_calibracion) &&
              all(m$fecha_maduracion < obj$fechas$inicio_calibracion), 'Fuga temporal en ajuste.')
  esperados <- c('hotel','lead_time','arrival_date_month','adults','children','babies',
                 'meal','market_segment','distribution_channel','is_repeated_guest',
                 'reserved_room_type','customer_type')
  verificar(identical(names(x), esperados) && identical(names(x), obj$datos$candidatos),
            'Predictores distintos del diccionario aprobado.')
  verificar(!anyNA(y) && all(y %in% c(0,1)) && sum(y) == 974L, 'Respuesta de ajuste inesperada.')
  # No se usan otras filas ni se conservan sus datos en el entorno de EDA.
  rm(obj)
  n <- nrow(x)
  salida <- file.path(cfg$ruta_resultados, 'eda')
  figs <- file.path('figuras', 'eda')
  dir.create(salida, recursive = TRUE, showWarnings = FALSE)
  dir.create(figs, recursive = TRUE, showWarnings = FALSE)
  verificar(dir.exists(salida) && dir.exists(figs), 'No se pudieron crear carpetas EDA.')
  exportar <- function(d, nombre) utils::write.csv(d, file.path(salida, paste0(nombre,'.csv')),
      row.names = FALSE, na = 'NA', fileEncoding = 'UTF-8')
  # PNG reproducible, textos negros y fondo blanco. No cambia el dispositivo de RStudio.
  grafico <- function(nombre, dibujar, ancho = 1600, alto = 1000) {
    grDevices::png(file.path(figs, paste0(nombre,'.png')), width = ancho, height = alto,
                   res = 150, bg = 'white')
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(col = 'black', col.axis = 'black', col.lab = 'black', col.main = 'black',
                  fg = 'black', bg = 'white', mar = c(5,5,4,2)+0.1)
    dibujar()
  }
  # Tasas descriptivas; sin inferencia de independencia (reservas sin ID unico).
  tasa_grupo <- function(g) {
    g <- as.character(g); g[is.na(g)] <- '(Faltante)'
    grupos <- split(seq_along(g), g, drop = TRUE)
    out <- do.call(rbind, lapply(names(grupos), function(k) {
      j <- grupos[[k]]; p <- sum(y[j] == 1)
      data.frame(grupo = k, n = length(j), positivos = p, negativos = length(j)-p,
                 prevalencia_pct = 100*p/length(j), stringsAsFactors = FALSE)
    }))
    rownames(out) <- NULL; out
  }
  respuesta <- data.frame(n = n, positivos = sum(y), negativos = sum(y == 0),
                          prevalencia_pct = 100*mean(y), accuracy_mayoritaria_pct = 100*max(mean(y),1-mean(y)))
  hotel <- tasa_grupo(x$hotel)
  mensual <- tasa_grupo(format(m$fecha_corte, '%Y-%m'))
  mensual <- mensual[order(mensual$grupo), ]
  faltantes <- data.frame(variable = names(x), faltantes = colSums(is.na(x)),
                         porcentaje = 100*colSums(is.na(x))/n, row.names = NULL)
  num <- c('lead_time','adults','children','babies')
  catvars <- setdiff(names(x), num)
  resumen_num <- function(z, variable, grupo) {
    v <- z[!is.na(z)]
    if (!length(v)) return(data.frame(variable, grupo, n=0L, faltantes=length(z), media=NA_real_,
       sd=NA_real_, minimo=NA_real_, q1=NA_real_, mediana=NA_real_, q3=NA_real_, maximo=NA_real_, extremos_riq=NA_integer_))
    q <- stats::quantile(v, c(.25,.5,.75), names=FALSE, type=7)
    riq <- q[3]-q[1]
    data.frame(variable, grupo, n=length(v), faltantes=sum(is.na(z)), media=mean(v), sd=stats::sd(v),
       minimo=min(v), q1=q[1], mediana=q[2], q3=q[3], maximo=max(v),
       extremos_riq=sum(v < q[1]-1.5*riq | v > q[3]+1.5*riq))
  }
  numericas <- do.call(rbind, lapply(num, function(v) rbind(
      resumen_num(x[[v]], v, 'Total'), resumen_num(x[[v]][y==0], v, 'Negativa'),
      resumen_num(x[[v]][y==1], v, 'Positiva'))))
  categoricas <- do.call(rbind, lapply(catvars, function(v) {
    a <- tasa_grupo(x[[v]]); data.frame(variable=v, a, baja_frecuencia=a$n<30L)
  }))
  # Tramos fijos ilustrativos, NO utilizados como transformacion del modelo.
  anticipacion <- tasa_grupo(cut(x$lead_time, breaks=c(0,7,30,90,180,Inf),
    labels=c('1-7','8-30','31-90','91-180','181+'), right=TRUE))
  anticipacion <- anticipacion[match(c('1-7','8-30','31-90','91-180','181+'), anticipacion$grupo), ]
  ocupantes <- x$adults + x$children + x$babies
  calidad <- data.frame(control=c('Cero ocupantes con conteos completos',
     'Perfiles de predictores identicos adicionales (no duplicados confirmados)',
     'Predictores con faltantes', 'Predictores constantes observados'),
    cantidad=c(sum(ocupantes==0,na.rm=TRUE),sum(duplicated(x)),sum(faltantes$faltantes>0),
      sum(vapply(x,function(z) length(unique(z[!is.na(z)]))<=1L,logical(1)))))
  verificar(sum(hotel$n)==n && sum(hotel$positivos)==sum(y) && sum(mensual$n)==n &&
              sum(mensual$positivos)==sum(y), 'Agregados inconsistentes.')
  verificar(sum(hotel$positivos[hotel$grupo=='City Hotel'])==741L &&
              sum(hotel$positivos[hotel$grupo=='Resort Hotel'])==233L, 'Conteos por hotel inesperados.')
  exportar(respuesta,'01_respuesta'); exportar(hotel,'02_prevalencia_hotel')
  exportar(mensual,'03_prevalencia_mensual'); exportar(faltantes,'04_faltantes')
  exportar(numericas,'05_numericas'); exportar(categoricas,'06_categoricas')
  exportar(anticipacion,'07_anticipacion'); exportar(calidad,'08_calidad')
  grafico('01_distribucion_clases', function() {
    v <- c(sum(y==0),sum(y==1)); b <- graphics::barplot(v, names.arg=c('No cancelada','Cancelacion / inasistencia'),
      col=c('grey75','grey35'), border='black', ylim=c(0,max(v)*1.18), ylab='Reservas',
      main='Distribucion de clases - bloque de ajuste')
    graphics::text(b,v,labels=sprintf('%d (%.2f%%)',v,100*v/n),pos=3,cex=.9)
  })
  grafico('02_prevalencia_hotel', function() {
    v <- hotel$prevalencia_pct; b <- graphics::barplot(v,names.arg=hotel$grupo,col='grey65',border='black',
      ylim=c(0,max(v)*1.35),ylab='Prevalencia (%)',main='Prevalencia por tipo de hotel')
    graphics::abline(h=respuesta$prevalencia_pct,lty=2)
    graphics::text(b,v,labels=sprintf('%.2f%% (%d/%d)',v,hotel$positivos,hotel$n),pos=3,cex=.85)
  })
  grafico('03_prevalencia_mensual', function() {
    graphics::par(mar=c(8,5,4,2)+.1)
    j <- seq_len(nrow(mensual)); v <- mensual$prevalencia_pct
    graphics::plot(j,v,type='b',pch=19,xaxt='n',ylim=c(0,max(v)*1.1),xlab='',ylab='Prevalencia (%)',
      main='Evolucion mensual al instante de prediccion')
    graphics::axis(1,at=j,labels=mensual$grupo,las=2,cex.axis=.8)
    graphics::abline(h=respuesta$prevalencia_pct,lty=2)
    graphics::mtext('Bloque de ajuste; meses extremos pueden ser parciales',side=1,line=6,cex=.8)
  })
  grafico('04_distribucion_anticipacion', function() {
    graphics::hist(x$lead_time,breaks=seq(0, ceiling(max(x$lead_time)/30)*30, by=30),
      col='grey75',border='black',main='Anticipacion de reserva - ajuste',xlab='Dias',ylab='Frecuencia')
    graphics::abline(v=stats::median(x$lead_time),lty=2,lwd=2)
  })
  grafico('05_anticipacion_por_clase', function() {
    graphics::boxplot(x$lead_time ~ factor(y,levels=c(0,1),labels=c('No cancelada','Cancelacion / inasistencia')),
      col='grey75',outline=TRUE,ylab='Dias',main='Anticipacion de reserva segun clase')
  })
  grafico('06_prevalencia_anticipacion', function() {
    a <- anticipacion[!is.na(anticipacion$n),]; v <- a$prevalencia_pct
    b <- graphics::barplot(v,names.arg=a$grupo,ylim=c(0,max(v)*1.3),col='grey65',border='black',
      ylab='Prevalencia (%)',xlab='Anticipacion (dias)',main='Prevalencia por tramo de anticipacion')
    graphics::abline(h=respuesta$prevalencia_pct,lty=2)
    graphics::text(b,v,labels=sprintf('%.2f%%\nn=%d',v,a$n),pos=3,cex=.75)
  })
  writeLines(c('EDA DESCRIPTIVO - ETAPA 04', paste('MD5 CSV documentado:',cfg$md5_esperado),
    paste('MD5 desarrollo.rds:',unname(tools::md5sum(ruta))),paste('N ajuste:',n),
    paste('Positivos:',sum(y)),paste('Prevalencia (%):',round(100*mean(y),4)),
    paste('Rango de corte:',min(m$fecha_corte),max(m$fecha_corte)),
    'Solo se resumio bloques$ajuste. No se consultaron etiquetas ni predictores de calibracion, politica o test.',
    'Tasas descriptivas: no implican causalidad; dependencia de reservas no descartable.',
    'Los perfiles identicos no demuestran duplicacion tecnica. No se eliminan filas.',
    'Cercas RIQ son exploratorias, especialmente si RIQ=0. No se eliminan extremos.',
    'Meses parciales y maduracion diferencial pueden afectar tasas mensuales.',
    'No se seleccionan variables ni se ajustan transformaciones con este EDA global de ajuste.',
    'Los folds internos ya estan fijados; cualquier aprendizaje se hara dentro de cada entrenamiento.',
    'El desbalance motiva PR-AUC y evaluacion de costo junto con calibracion; no fija un ganador.',
    'No se han entrenado modelos. Accuracy mayoritaria descriptiva, no resultado fuera de muestra.',
    '',capture.output(utils::sessionInfo())), file.path(salida,'09_registro_eda.txt'))
  cat('[OK] EDA restringido al bloque de ajuste:',n,'reservas\n')
  cat('[OK] Positivos:',sum(y),'| Negativos:',sum(y==0),'| Prevalencia:',round(100*mean(y),2),'%\n')
  print(hotel,row.names=FALSE)
  cat('[OK] Predictores:',ncol(x),'| Faltantes totales:',sum(faltantes$faltantes),'\n')
  cat('[OK] 8 tablas y registro en',salida,'| 6 figuras en',figs,'\n')
  cat('EDA COMPLETADO. Calibracion, politica y test sin evaluar. Pendiente preprocesamiento y baseline.\n')
  invisible(respuesta)
}

ejecutar_eda_hotel()
