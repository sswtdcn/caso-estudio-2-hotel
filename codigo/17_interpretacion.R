# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 17: interpretacion posterior a la evaluacion final.
# NO cambia modelo, calibrador, umbral, cupo ni decisiones del test.
# Importancia exploratoria: permutacion agrupada de variables originales,
# exclusivamente en una muestra aleatoria del bloque de politica ya utilizado.
# Ejecutar desde la raiz del .Rproj; no instala paquetes.

hotel_ejecutar_17 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  ruta_f <- 'resultados/politica/sistema_congelado.rds'
  ruta_d <- 'resultados/particion/desarrollo.rds'
  archivos <- c(congelado=ruta_f,desarrollo=ruta_d,
    metricas='resultados/test_final/01_metricas_test.csv',
    diferencia='resultados/test_final/02_comparacion_vs_baseline.csv',
    pred_test='resultados/test_final/03_predicciones_test.csv',
    diario='resultados/test_final/04_control_capacidad_diaria.csv',
    grupos='resultados/test_final/05_subgrupos_hotel.csv',
    incertidumbre='resultados/test_final/08_incertidumbre_costos.csv',
    huellas_test='resultados/test_final/10_integridad_fuentes.csv',
    pred_pol='resultados/politica/14_predicciones_politica_seleccionada.csv',
    sens='resultados/politica/12_sensibilidad_sistema_fijo.csv',
    codigo05='codigo/05_preprocesamiento_baseline.R',codigo07='codigo/07_knn.R')
  verificar(all(file.exists(archivos)),paste('Faltan:',paste(archivos[!file.exists(archivos)],collapse=', ')))
  huellas <- unname(tools::md5sum(archivos))
  leer <- function(k) utils::read.csv(archivos[[k]],stringsAsFactors=FALSE,fileEncoding='UTF-8')
  f <- readRDS(ruta_f); dev <- readRDS(ruta_d)
  verificar(identical(f$version,'15.1')&&identical(f$md5_csv,dev$md5_csv)&&identical(f$fechas,dev$fechas),'Sistema o particion incompatible.')
  verificar(all(file.exists(names(f$huellas)))&&identical(unname(tools::md5sum(names(f$huellas))),unname(f$huellas)), 'Una fuente congelada cambio. No continuar.')
  ht <- leer('huellas_test')
  verificar(all(file.exists(ht$archivo))&&identical(unname(tools::md5sum(ht$archivo)),as.character(ht$md5)), 'Fuentes de test distintas de etapa 16.')
  verificar(identical(f$sistema$modelo,'KNN')&&identical(f$sistema$variante,'original')&&
    isTRUE(all.equal(f$sistema$umbral,.2))&&isTRUE(all.equal(f$sistema$capacidad,.1))&&
    f$sistema$c_fp==1&&f$sistema$c_fn==10,'Sistema distinto del aprobado. No adaptar usando test.')
  modelo <- readRDS(f$sistema$ruta_modelo)
  verificar(identical(modelo$motor,'FNN_kd_tree')&&modelo$k==201L&&identical(modelo$variante,'suavizada')&&modelo$n_ajuste==38250L,'KNN guardado incompatible.')
  cat('[OK] Sistema congelado y fuentes de test verificados.\n')
  # Cargar exclusivamente definiciones, sin repetir ninguna etapa.
  e <- new.env(parent=globalenv()); op <- options(hotel.ejecutar_05=FALSE,hotel.ejecutar_07=FALSE)
  on.exit(options(op),add=TRUE)
  source(archivos[['codigo05']],local=e,encoding='UTF-8')
  source(archivos[['codigo07']],local=e,encoding='UTF-8')
  mt <- leer('metricas'); dif <- leer('diferencia'); pt <- leer('pred_test'); pp <- leer('pred_pol'); diario <- leer('diario'); sg <- leer('grupos'); inc <- leer('incertidumbre'); sens <- leer('sens')
  pol <- f$resultados_politica
  separar <- function(d,n) {
    a <- d[d$rol=='sistema',,drop=FALSE]; b <- d[d$rol=='baseline',,drop=FALSE]
    a <- a[order(a$id_fila),,drop=FALSE]; b <- b[order(b$id_fila),,drop=FALSE]
    verificar(nrow(a)==n&&nrow(b)==n&&nrow(d)==2L*n&&!anyDuplicated(a$id_fila)&&
      identical(a$id_fila,b$id_fila)&&identical(a$y,b$y)&&identical(a$fecha_corte,b$fecha_corte)&&
      identical(a$hotel,b$hotel)&&all(a$y%in%c(0,1))&&all(a$accion%in%c(0,1))&&all(b$accion%in%c(0,1)), 'Predicciones incompatibles.')
    list(sistema=a,baseline=b)
  }
  t <- separar(pt,15843L); p <- separar(pp,4717L)
  cf <- f$escenario$c_fp; cn <- f$escenario$c_fn
  resumir <- function(a,bloque,rol) {
    m <- e$hotel_metricas(a$y,a$probabilidad,a$accion,cf,cn)
    data.frame(bloque=bloque,rol=rol,m,acciones=sum(a$accion),tasa_accion=mean(a$accion),
      costo_por_1000=1000*m$costo/m$n,prob_media=mean(a$probabilidad),
      sesgo_prob=mean(a$probabilidad)-mean(a$y),
      lift=if(sum(a$accion)>0&&mean(a$y)>0)m$precision/mean(a$y)else NA_real_)
  }
  periodos <- rbind(resumir(p$sistema,'politica','sistema'),resumir(p$baseline,'politica','baseline'),
                    resumir(t$sistema,'test','sistema'),resumir(t$baseline,'test','baseline'))
  verificar(identical(as.integer(periodos$costo),c(1443L,1520L,2851L,2840L))&&
    identical(as.integer(periodos$positivos),c(152L,152L,284L,284L)), 'Resultados distintos de ejecucion aprobada.')
  for(rol in c('sistema','baseline')) {
    a <- periodos[periodos$bloque=='test'&periodos$rol==rol,]; b <- mt[mt$rol==rol,]
    verificar(nrow(b)==1L&&all(vapply(c('tp','fp','fn','tn','costo','roc_auc','pr_auc','log_loss','brier'),function(k)
      isTRUE(all.equal(a[[k]],b[[k]],tolerance=1e-9)),logical(1))), 'Metricas exportadas no se reproducen.')
  }
  verificar(all(diario$acciones<=diario$cupo)&&sum(diario$acciones[diario$rol=='sistema'])==sum(t$sistema$accion), 'Cupos de test inconsistentes.')
  # Agregaciones descriptivas de predicciones YA guardadas. No se predice nuevamente en test.
  mensual <- do.call(rbind,lapply(c('politica','test'),function(bl) {
    d <- if(bl=='politica') p else t
    do.call(rbind,lapply(names(d),function(rol) {
      a <- d[[rol]]; mes <- format(as.Date(a$fecha_corte),'%Y-%m')
      do.call(rbind,lapply(split(seq_len(nrow(a)),mes),function(ix) {
        z <- resumir(a[ix,,drop=FALSE],bl,rol); data.frame(mes=mes[ix[1L]],z)
      }))
    }))
  }))
  mejora <- do.call(rbind,lapply(c('politica','test'),function(bl) {
    z <- periodos[periodos$bloque==bl,]; s <- z[z$rol=='sistema',]; b <- z[z$rol=='baseline',]
    data.frame(bloque=bl,costo_sistema=s$costo,costo_baseline=b$costo,mejora_costo=b$costo-s$costo,
      reduccion_pct=100*(b$costo-s$costo)/b$costo,mejora_por_1000=1000*(b$costo-s$costo)/s$n)
  }))
  verificar(isTRUE(all.equal(mejora$reduccion_pct[2],dif$reduccion_pct,tolerance=1e-9)), 'Diferencia final inconsistente.')
  cobertura <- sg[,c('rol','grupo','n','positivos','acciones','tp','fp','fn','precision','recall','costo_por_1000')]
  cobertura$prevalencia <- cobertura$positivos/cobertura$n; cobertura$tasa_accion <- cobertura$acciones/cobertura$n
  uso <- do.call(rbind,lapply(split(diario,diario$rol),function(a) data.frame(rol=a$rol[1L],dias=nrow(a),
    cupos=sum(a$cupo),acciones=sum(a$acciones),dias_con_acciones=sum(a$acciones>0),dias_exceso=sum(a$acciones>a$cupo),
    utilizacion=if(sum(a$cupo)>0)sum(a$acciones)/sum(a$cupo)else NA_real_)))
  cat('[OK] Resultados de politica y test reconciliados; sin nuevas predicciones en test.\n')
  # Importancia global exploratoria en bloque de politica (no test).
  # Dos permutaciones de cada variable original sobre una muestra uniforme
  # de 1000 reservas. Se conserva el conjunto de dummies de cada variable.
  # El objetivo es describir sensibilidad del modelo fijo, no seleccionar variables.
  verificar(requireNamespace('FNN',quietly=TRUE),'Falta el paquete FNN ya utilizado en etapa 07.')
  i <- dev$bloques$politica; meta <- dev$datos$metadatos[i,,drop=FALSE]
  x <- dev$datos$predictores[i,,drop=FALSE]; y <- dev$datos$respuesta[i]
  j <- match(meta$id_fila,p$sistema$id_fila)
  verificar(length(i)==4717L&&!anyNA(j)&&!anyDuplicated(j)&&all(y==p$sistema$y[j]), 'Bloque de politica incompatible.')
  set.seed(f$semilla+17L)
  ids <- sort(sample.int(nrow(x),1000L,replace=FALSE)); xs <- x[ids,,drop=FALSE]; ys <- y[ids]
  verificar(length(unique(ys))==2L,'Muestra exploratoria sin ambas clases; no interpretar importancia.')
  a <- e$hotel_aplicar_pre(modelo$pre,xs)$escalada
  verificar(identical(colnames(a),modelo$columnas)&&identical(names(xs),modelo$pre$variables),'Columnas del modelo distintas.')
  predecir <- function(z) as.numeric(e$hotel_prob_knn(modelo$x,modelo$y,z,as.integer(modelo$k),modelo$fuerza)[[modelo$variante]][,1L])
  p0 <- predecir(a); verificar(isTRUE(all.equal(p0,p$sistema$probabilidad[j[ids]],tolerance=1e-10)),'Predicciones de referencia no coinciden con politica.')
  ll0 <- e$hotel_metricas(ys,p0)$log_loss
  cat('[OK] Importancia exploratoria: 1000 reservas de politica | Positivos:',sum(ys),'| 2 permutaciones por variable.\n'); flush.console()
  set.seed(f$semilla+18L)
  perm <- replicate(2L,sample.int(nrow(a)),simplify=FALSE)
  res <- list(); z <- 0L
  for(v in names(xs)) {
    cols <- which(colnames(a)==v|startsWith(colnames(a),paste0(v,'__')))
    cat('Interpretando',v,'...\n'); flush.console()
    for(r in seq_along(perm)) {
      b <- a
      if(length(cols)) b[,cols] <- a[perm[[r]],cols,drop=FALSE]
      q <- if(length(cols))predecir(b) else p0
      z <- z+1L; res[[z]] <- data.frame(variable=v,repeticion=r,n=nrow(a),positivos=sum(ys),columnas=length(cols),
        log_loss_referencia=ll0,log_loss_permutado=e$hotel_metricas(ys,q)$log_loss,
        delta_log_loss=e$hotel_metricas(ys,q)$log_loss-ll0)
    }
  }
  detalle <- do.call(rbind,res)
  imp <- do.call(rbind,lapply(split(detalle,detalle$variable),function(d) data.frame(variable=d$variable[1L],columnas=d$columnas[1L],
    delta_media=mean(d$delta_log_loss),delta_min=min(d$delta_log_loss),delta_max=max(d$delta_log_loss),repeticiones=nrow(d))))
  imp <- imp[order(-imp$delta_media,imp$variable),,drop=FALSE]
  # Verificar nuevamente integridad de entradas y sistema antes de exportar.
  verificar(identical(huellas,unname(tools::md5sum(archivos)))&&identical(unname(tools::md5sum(names(f$huellas))),unname(f$huellas)), 'Una fuente cambio durante interpretacion.')
  salida <- 'resultados/interpretacion'; figs <- 'figuras/interpretacion'
  dir.create(salida,recursive=TRUE,showWarnings=FALSE); dir.create(figs,recursive=TRUE,showWarnings=FALSE)
  exp <- function(d,n) utils::write.csv(d,file.path(salida,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exp(periodos,'01_comparacion_politica_test.csv'); exp(mejora,'02_mejora_costos.csv'); exp(mensual,'03_resultados_mensuales.csv')
  exp(cobertura,'04_cobertura_hotel.csv'); exp(uso,'05_utilizacion_cupos.csv'); exp(inc,'06_incertidumbre_costos.csv')
  exp(imp,'07_importancia_permutacion.csv'); exp(detalle,'08_importancia_detalle.csv'); exp(sens,'09_sensibilidad_politica_fija.csv')
  exp(data.frame(archivo=unname(archivos),md5=huellas),'10_integridad_fuentes.csv')
  exp(data.frame(id_fila=meta$id_fila[ids]),'11_muestra_importancia.csv')
  # Graficos en blanco y negro; sin cifras manuales.
  png <- function(n,fun,w=1500,h=1000) {
    grDevices::png(file.path(figs,n),width=w,height=h,res=160,bg='white'); on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(col='black',col.axis='black',col.lab='black',col.main='black',mar=c(5,5,4,2)); fun()
  }
  png('01_generalizacion_costo.png',function() {
    v <- mejora$reduccion_pct; ylim <- range(c(0,v,inc$p025[inc$metrica=='reduccion_pct'],inc$p975[inc$metrica=='reduccion_pct']))
    ylim <- ylim+c(-1,1); b <- graphics::barplot(v,names.arg=c('Politica','Test'),col=c('grey45','grey75'),ylim=ylim,
      ylab='Reduccion de costo (%)',main='La ventaja operacional no se mantiene en test')
    graphics::abline(h=0,col='black'); graphics::text(b,v+ifelse(v>=0,.25,-.25),sprintf('%.2f%%',v),col='black',pos=ifelse(v>=0,3,1))
    k <- inc[inc$metrica=='reduccion_pct',]; graphics::arrows(b[2],k$p025,b[2],k$p975,angle=90,code=3,length=.08,lwd=2)
  })
  png('02_deriva_prevalencia.png',function() {
    d <- mensual[mensual$rol=='sistema',]; d <- d[order(d$mes),]; fecha <- as.Date(paste0(d$mes,'-01'))
    graphics::plot(fecha,100*d$prevalencia,type='n',ylim=c(0,1.15*max(100*c(d$prevalencia,d$prob_media))),
      xlab='Mes de corte',ylab='Porcentaje',main='Prevalencia y riesgo medio predicho')
    for(bl in c('politica','test')) {i <- d$bloque==bl; graphics::lines(fecha[i],100*d$prevalencia[i],type='b',pch=16,col='black'); graphics::lines(fecha[i],100*d$prob_media[i],type='b',pch=1,lty=2,col='grey45')}
    graphics::legend('topright',c('Observado','Predicho'),lty=1:2,pch=c(16,1),col=c('black','grey45'),bty='n',text.col='black')
  })
  png('03_importancia_permutacion.png',function() {
    d <- imp[nrow(imp):1L,]; graphics::par(mar=c(5,12,4,2)); lim <- range(c(0,d$delta_min,d$delta_max)); ancho <- max(diff(lim),1e-5)
    b <- graphics::barplot(d$delta_media,horiz=TRUE,names.arg=d$variable,las=1,col='grey65',xlim=lim+c(-1,1)*.15*ancho,
      main='Sensibilidad exploratoria de KNN (politica)',xlab='Aumento medio de log-loss al permutar')
    graphics::abline(v=0,col='black'); graphics::segments(d$delta_min,b,d$delta_max,b,col='black',lwd=2)
  })
  writeLines(c('ETAPA 17 - INTERPRETACION POSTERIOR AL TEST',
    'No se cambia ni reentrena ningun modelo, calibrador, umbral, cupo o costo. Test: solo agregacion de predicciones guardadas.',
    'El KNN seleccionado en politica no reduce costo en test. No se recomienda desplegar la politica automatizada bajo los supuestos principales.',
    'La referencia sin intervencion tiene menor costo observado; el intervalo bootstrap descriptivo incluye cero.',
    'Discriminacion moderada, recall muy bajo; todas las acciones de test corresponden al hotel urbano.',
    'La prevalencia cambia entre ajuste, calibracion, politica y test; cambio de prevalencia no demuestra por si solo cambio causal ni concept drift.',
    'La importancia por permutacion usa 1000 filas aleatorias de politica, 2 repeticiones, semillas derivadas de 2026; no consulta test.',
    'Las dummies de una variable se permutan juntas; delta positivo significa aumento de log-loss; rango entre repeticiones no es intervalo de confianza.',
    'Es un diagnostico exploratorio del modelo fijo; muestra pequena y eventos raros, predictores correlacionados y combinaciones artificiales pueden distorsionar el ranking. No causalidad ni seleccion de variables.',
    'Sensibilidad de costos y cupos recuperada de politica (no optimizada en test). Costos relativos simulados, no efecto causal de contactar.',
    'Monitoreo propuesto: por mes y hotel, prevalencia con etiquetas maduras, PR-AUC, log-loss, calibracion, recall, precision, costo y cobertura/cupo; revisar datos faltantes, niveles nuevos y distribuciones de predictores.',
    'Antes de desplegar: validar prospectivamente en nuevas reservas, comprobar disponibilidad de variables al corte, definir costos y eficacia de contacto con el hotel; si se redisenia, usar otro test.',
    'Limitaciones: dos hoteles, 2015-2017, elegibilidad retrospectiva, sin identificadores de cliente/reserva ni historial completo, dataset conocido previamente.',
    '',capture.output(utils::sessionInfo())),file.path(salida,'12_registro_interpretacion.txt'))
  print(mejora,row.names=FALSE); print(uso,row.names=FALSE); cat('\nImportancia exploratoria (delta log-loss):\n'); print(imp,row.names=FALSE)
  cat('[OK] 12 variables | 24 permutaciones | 11 tablas y registro | 3 figuras.\n')
  cat('INTERPRETACION COMPLETADA. Sistema y test sin cambios. Pendiente exportacion final.\n')
  invisible(list(periodos=periodos,mejora=mejora,importancia=imp))
}

if(isTRUE(getOption('hotel.ejecutar_17',TRUE))) hotel_ejecutar_17()
