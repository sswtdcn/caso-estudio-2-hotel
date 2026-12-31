# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 16: evaluacion final del sistema CONGELADO frente al baseline.
# No entrenar, calibrar, seleccionar umbrales ni modificar decisiones con test.
# Antecedente: Grupo 8, etapas 20 y 21. Reutiliza funciones de etapas 02, 14 y 15.
# Ejecutar desde la raiz del .Rproj. No instala paquetes.

hotel_control_16 <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)

# Curvas con empates agrupados, PR por escalones (average precision).
hotel_curvas_16 <- function(y,p) {
  o <- order(p,decreasing=TRUE); fin <- cumsum(rle(p[o])$lengths)
  tp <- cumsum(y[o]==1)[fin]; fp <- fin-tp
  data.frame(fpr=c(0,fp/sum(y==0)),recall=c(0,tp/sum(y==1)),
    precision=c(1,tp/fin),umbral=c(Inf,p[o][fin]))
}

# Bootstrap pareado de bloques circulares de 7 dias, sobre decisiones fijas.
# Es una sensibilidad descriptiva a la variacion temporal, no un IC exacto:
# supone dependencia local y no representa incertidumbre de reentrenamiento.
hotel_boot_costos_16 <- function(diario,semilla,B=2000L,L=7L) {
  dias <- seq(min(diario$fecha_corte),max(diario$fecha_corte),by='day')
  n <- length(dias); hotel_control_16(n>=L,'Dias insuficientes para bootstrap.')
  a <- diario[diario$rol=='sistema',]; b <- diario[diario$rol=='baseline',]
  j <- match(dias,a$fecha_corte); k <- match(dias,b$fecha_corte)
  hotel_control_16(identical(is.na(j),is.na(k)), 'Dias de sistema y baseline incompatibles.')
  ns <- a$n[j]; cs <- a$costo[j]; cb <- b$costo[k]
  ns[is.na(ns)] <- 0; cs[is.na(cs)] <- 0; cb[is.na(cb)] <- 0
  set.seed(semilla)
  r <- replicate(B, {
    inicios <- sample.int(n,ceiling(n/L),replace=TRUE)
    idx <- as.vector(outer(0:(L-1L),inicios-1L,'+') %% n + 1L)[seq_len(n)]
    nt <- sum(ns[idx]); base <- sum(cb[idx]); sis <- sum(cs[idx])
    c(mejora_por_1000=if(nt>0)1000*(base-sis)/nt else NA_real_,
      reduccion_pct=if(base>0)100*(base-sis)/base else NA_real_)
  })
  obs <- c(mejora_por_1000=1000*(sum(cb)-sum(cs))/sum(ns),
    reduccion_pct=if(sum(cb)>0)100*(sum(cb)-sum(cs))/sum(cb) else NA_real_)
  do.call(rbind,lapply(seq_along(obs),function(i) {
    z <- r[i,is.finite(r[i,])]; q <- if(length(z)) stats::quantile(z,c(.025,.975),names=FALSE) else c(NA_real_,NA_real_)
    data.frame(metrica=names(obs)[i],observado=unname(obs[i]),p025=q[1],p975=q[2],
      replicas_validas=length(z),replicas=B,bloque_dias=L)
  }))
}

hotel_ejecutar_16 <- function() {
  v <- hotel_control_16
  v(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre el proyecto .Rproj.')
  rf <- 'resultados/politica/sistema_congelado.rds'
  rd <- 'resultados/particion/desarrollo.rds'
  rt <- 'resultados/particion/manifiesto_test.rds'
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  fuentes_min <- c(rf,rd,rt,rp,'codigo/02_auditoria_datos.R','codigo/14_calibracion.R','codigo/15_politica_operacional.R')
  v(all(file.exists(fuentes_min)),paste('Faltan archivos:',paste(fuentes_min[!file.exists(fuentes_min)],collapse=', ')))
  hash_freeze <- unname(tools::md5sum(rf)); hash_manifiesto <- unname(tools::md5sum(rt))
  f <- readRDS(rf); dev <- readRDS(rd); man <- readRDS(rt); pre <- readRDS(rp)
  v(identical(f$version,'15.1')&&identical(f$md5_csv,man$md5_csv)&&identical(f$md5_csv,dev$md5_csv)&&
    identical(f$md5_csv,pre$md5_csv)&&identical(f$fechas,dev$fechas)&&identical(man$inicio_test,f$fechas$inicio_test)&&
    identical(f$semilla,pre$semilla),'Sistema, manifiesto o particion incompatibles.')
  v(length(f$huellas)>0L&&!is.null(names(f$huellas))&&all(file.exists(names(f$huellas)))&&
    identical(unname(tools::md5sum(names(f$huellas))),unname(f$huellas)),
    'Una fuente congelada cambio. No continuar ni reajustar con test.')
  v(length(man$id_fila)==15843L&&!anyNA(man$id_fila)&&!anyDuplicated(man$id_fila)&&
    !length(intersect(man$id_fila,dev$datos$metadatos$id_fila)), 'Manifiesto test incompatible o solapado.')
  v(identical(pre$md5_particion,unname(tools::md5sum(rd)))&&
    all(dev$datos$metadatos$fecha_maduracion[unlist(dev$bloques,use.names=FALSE)]<f$fechas$inicio_test),
    'Maduracion de desarrollo incompatible.')
  # Recuperar funciones sin ejecutar etapas anteriores.
  h <- new.env(parent=globalenv()); op <- options(hotel.ejecutar_14=FALSE,hotel.ejecutar_15=FALSE)
  on.exit(options(op),add=TRUE)
  source('codigo/14_calibracion.R',local=h,encoding='UTF-8')
  source('codigo/15_politica_operacional.R',local=h,encoding='UTF-8')
  e <- h$hotel_cargar_funciones_14()
  # El script 02 tiene una llamada final incondicional. Solo cargar definiciones.
  a <- new.env(parent=globalenv()); expr <- parse(file='codigo/02_auditoria_datos.R',encoding='UTF-8')
  v(identical(paste(deparse(expr[[length(expr)]]),collapse=''), 'ejecutar_auditoria_hotel()'), 'Estructura de script 02 distinta; revisar antes de abrir test.')
  for(i in seq_len(length(expr)-1L)) eval(expr[[i]],envir=a)
  politicas <- list(sistema=f$sistema,baseline=f$baseline)
  modelos <- lapply(politicas,function(s) {
    v(isTRUE(s$c_fp==f$escenario$c_fp)&&isTRUE(s$c_fn==f$escenario$c_fn)&&
      isTRUE(s$capacidad==f$escenario$capacidad)&&identical(s$semilla,f$semilla)&&
      identical(s$variante,s$calibrador$tipo),'Politica congelada inconsistente.')
    if(s$modelo=='Baseline') return(s$modelo_baseline)
    v(length(s$ruta_modelo)==1L&&s$ruta_modelo%in%names(f$huellas),'Modelo no incluido en huellas congeladas.')
    m <- readRDS(s$ruta_modelo)
    v(identical(m$md5_csv,f$md5_csv)&&identical(m$md5_preprocesamiento,unname(tools::md5sum(rp)))&&
      m$n_ajuste==38250L&&identical(m$pre,pre$ajuste_final$pre),'Modelo guardado incompatible.')
    m
  })
  v(identical(modelos$baseline$motor,'baseline')&&
    isTRUE(all.equal(modelos$baseline$prevalencia,mean(pre$ajuste_final$y))), 'Baseline incompatible.')
  # Prueba sintetica: cupo diario y ausencia de intervencion.
  z <- h$hotel_clase_politica_15(rep(.3,20),rep(as.Date('2017-01-01'),20),1:20,.2,.1,f$semilla)
  v(sum(z)==2L&&sum(h$hotel_clase_politica_15(rep(.3,20),rep(as.Date('2017-01-01'),20),1:20,Inf,.1,f$semilla))==0L,
    'Fallo prueba sintetica de politica.')
  cat('[OK] Sistema congelado, huellas y manifiesto verificados.\n')
  cat('Sistema:',f$sistema$modelo,'| Variante:',f$sistema$variante,'| Umbral:',f$sistema$umbral,'| Cupo:',100*f$sistema$capacidad,'%\n')
  cat('Abriendo test reservado; no se reajusta ninguna decision.\n'); flush.console()
  # Reutilizar exactamente la elegibilidad original y verificar TODOS los IDs.
  obj <- a$preparar_cohorte_hotel(); coh <- obj$cohorte
  v(identical(obj$config$md5_esperado,f$md5_csv)&&identical(coh$candidatos,dev$datos$candidatos), 'CSV o esquema distinto.')
  m <- coh$metadatos; test <- which(m$fecha_corte>=man$inicio_test)
  v(identical(sort(m$id_fila[test]),sort(man$id_fila)), 'La cohorte test no coincide con el manifiesto.')
  i <- test[order(m$fecha_corte[test],m$id_fila[test])]; meta <- m[i,,drop=FALSE]
  x <- coh$predictores[i,,drop=FALSE]; y <- coh$respuesta[i]
  fecha <- meta$fecha_corte; id <- meta$id_fila
  v(nrow(x)==15843L&&length(y)==15843L&&all(y%in%c(0,1))&&length(unique(y))==2L&&
    !anyDuplicated(id)&&all(meta$fecha_maduracion>fecha)&&all(fecha>=f$fechas$inicio_test),'Test invalido.')
  rm(obj,coh,m); invisible(gc(verbose=FALSE))
  cat('[OK] Test reservado:',length(y),'| Positivos:',sum(y),'| Dias:',length(unique(fecha)),'\n'); flush.console()
  # Calcular SOLO el sistema seleccionado y baseline; no comparar otros modelos.
  pred <- diario <- metricas <- subgrupos <- bins <- curvas <- registros <- list()
  for(rol in names(politicas)) {
    s <- politicas[[rol]]; mo <- modelos[[rol]]
    cat('Evaluando politica fija:',rol,'(',s$modelo,') ...\n'); flush.console()
    if(mo$motor!='baseline') registros[[rol]] <- data.frame(rol=rol,e$hotel_aplicar_pre(mo$pre,x)$registro)
    p0 <- h$hotel_predecir_base_14(mo,x,e)
    p <- h$hotel_aplicar_calibrador_14(s$calibrador,p0)
    cl <- h$hotel_clase_politica_15(p,fecha,id,s$umbral,s$capacidad,s$semilla)
    r <- h$hotel_rango_diario_15(p,fecha,id,s$semilla)
    cupo <- floor(s$capacidad*r$n_dia+1e-10)
    v(all(cl==as.integer(p>=s$umbral & r$rango<=cupo)), 'Acciones incompatibles con regla congelada.')
    resumen <- function(ix,grupo) {
      met <- e$hotel_metricas(y[ix],p[ix],cl[ix],s$c_fp,s$c_fn)
      b <- h$hotel_bins_14(y[ix],p[ix])
      data.frame(rol=rol,modelo=s$modelo,variante=s$variante,configuracion=as.character(mo$configuracion),
        grupo=grupo,umbral=s$umbral,capacidad=s$capacidad,c_fp=s$c_fp,c_fn=s$c_fn,met,
        acciones=sum(cl[ix]),tasa_accion=mean(cl[ix]),costo_por_1000=1000*met$costo/met$n,
        prob_media=mean(p[ix]),sesgo_calibracion=mean(p[ix])-mean(y[ix]),
        ece=sum(b$n*abs(b$prob_media-b$frecuencia))/length(ix))
    }
    metricas[[rol]] <- resumen(seq_along(y),'Total')
    subgrupos[[rol]] <- do.call(rbind,lapply(split(seq_along(y),x$hotel),function(ix)resumen(ix,x$hotel[ix[1L]])))
    pred[[rol]] <- data.frame(rol=rol,modelo=s$modelo,variante=s$variante,id_fila=id,fecha_corte=fecha,
      hotel=x$hotel,y=y,prob_original=p0,probabilidad=p,accion=cl,rango_diario=r$rango,cupo_diario=cupo)
    diario[[rol]] <- do.call(rbind,lapply(split(seq_along(y),as.character(fecha)),function(ix) {
      ac <- sum(cl[ix]); v(ac<=cupo[ix[1L]],'Cupo diario excedido.')
      tp <- sum(y[ix]==1&cl[ix]==1); fp <- sum(y[ix]==0&cl[ix]==1); fn <- sum(y[ix]==1&cl[ix]==0)
      data.frame(rol=rol,fecha_corte=fecha[ix[1L]],n=length(ix),cupo=cupo[ix[1L]],acciones=ac,
        positivos=sum(y[ix]),tp=tp,fp=fp,fn=fn,costo=s$c_fp*fp+s$c_fn*fn)
    }))
    bins[[rol]] <- data.frame(rol=rol,h$hotel_bins_14(y,p))
    curvas[[rol]] <- data.frame(rol=rol,hotel_curvas_16(y,p))
  }
  mt <- do.call(rbind,metricas); sg <- do.call(rbind,subgrupos); pd <- do.call(rbind,pred)
  dd <- do.call(rbind,diario); bn <- do.call(rbind,bins); cv <- do.call(rbind,curvas)
  v(nrow(mt)==2L&&nrow(pd)==2L*length(y)&&all(dd$acciones<=dd$cupo)&&
    all(mt$tp+mt$fp+mt$fn+mt$tn==mt$n)&&all(mt$tp+mt$fn==sum(y)), 'Resultados de test inconsistentes.')
  for(rol in names(politicas)) {
    t <- mt[mt$rol==rol,]; g <- sg[sg$rol==rol,]; d <- dd[dd$rol==rol,]
    v(sum(g$n)==t$n&&sum(g$costo)==t$costo&&sum(d$costo)==t$costo&&sum(d$acciones)==t$acciones,'Subgrupos o dias inconsistentes.')
  }
  sis <- metricas$sistema; bas <- metricas$baseline
  dif <- data.frame(n=length(y),costo_sistema=sis$costo,costo_baseline=bas$costo,
    mejora_costo=bas$costo-sis$costo,mejora_por_1000=bas$costo_por_1000-sis$costo_por_1000,
    reduccion_pct=if(bas$costo>0)100*(bas$costo-sis$costo)/bas$costo else NA_real_,
    delta_roc_auc=sis$roc_auc-bas$roc_auc,delta_pr_auc=sis$pr_auc-bas$pr_auc,
    mejora_log_loss=bas$log_loss-sis$log_loss,mejora_brier=bas$brier-sis$brier)
  inc <- hotel_boot_costos_16(dd,f$semilla)
  v(identical(hash_freeze,unname(tools::md5sum(rf)))&&identical(hash_manifiesto,unname(tools::md5sum(rt)))&&
    identical(unname(tools::md5sum(names(f$huellas))),unname(f$huellas)), 'Fuentes modificadas durante evaluacion.')
  salida <- 'resultados/test_final'; figs <- 'figuras/test_final'
  dir.create(salida,recursive=TRUE,showWarnings=FALSE); dir.create(figs,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(salida,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(mt,'01_metricas_test.csv'); exportar(dif,'02_comparacion_vs_baseline.csv')
  exportar(pd,'03_predicciones_test.csv'); exportar(dd,'04_control_capacidad_diaria.csv')
  exportar(sg,'05_subgrupos_hotel.csv'); exportar(bn,'06_bins_calibracion_test.csv')
  exportar(cv,'07_puntos_curvas_roc_pr.csv'); exportar(inc,'08_incertidumbre_costos.csv')
  if(length(registros)) exportar(do.call(rbind,registros),'09_control_preprocesamiento.csv')
  fuentes <- unique(c(rf,rt,'codigo/02_auditoria_datos.R','codigo/01_configuracion.R','codigo/16_test_final.R',names(f$huellas)))
  exportar(data.frame(archivo=fuentes,md5=unname(tools::md5sum(fuentes))),'10_integridad_fuentes.csv')
  # Graficos en escala de grises con textos negros.
  dibujar <- function() {
    grDevices::png(file.path(figs,'01_curvas_roc_pr_test.png'),width=2000,height=1000,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mfrow=c(1,2),mar=c(5,5,4,2),col='black',col.axis='black',col.lab='black',col.main='black')
    s <- curvas$sistema; b <- curvas$baseline
    graphics::plot(s$fpr,s$recall,type='l',lwd=2,col='black',xlim=c(0,1),ylim=c(0,1),xlab='Tasa de falsos positivos',ylab='Recall',main='ROC en test')
    graphics::lines(b$fpr,b$recall,lty=2,lwd=2,col='grey50'); graphics::abline(0,1,lty=3,col='grey70')
    graphics::legend('bottomright',c('Sistema','Baseline'),lty=1:2,col=c('black','grey50'),lwd=2,bty='n',text.col='black')
    graphics::plot(s$recall,s$precision,type='n',xlim=c(0,1),ylim=c(0,1),xlab='Recall',ylab='Precision',main='Precision-Recall en test')
    # AP asigna precision al extremo derecho de cada incremento de recall.
    graphics::lines(s$recall,s$precision,type='S',lwd=2,col='black'); graphics::lines(b$recall,b$precision,type='S',lty=2,lwd=2,col='grey50')
    graphics::abline(h=mean(y),lty=3,col='grey70')
    graphics::legend('topright',c('Sistema','Baseline','Prevalencia'),lty=1:3,col=c('black','grey50','grey70'),bty='n',text.col='black')
  }; dibujar()
  dibujar2 <- function() {
    grDevices::png(file.path(figs,'02_calibracion_test.png'),width=1300,height=1200,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mar=c(5,5,4,2),col='black',col.axis='black',col.lab='black',col.main='black')
    lim <- 1.06*max(.05,bn$prob_media,bn$frecuencia)
    graphics::plot(NA,xlim=c(0,lim),ylim=c(0,lim),asp=1,xlab='Probabilidad media',ylab='Frecuencia observada',main='Calibracion externa en test')
    graphics::abline(0,1,lty=3,col='grey60')
    graphics::lines(bins$sistema$prob_media,bins$sistema$frecuencia,type='b',pch=16,col='black')
    graphics::lines(bins$baseline$prob_media,bins$baseline$frecuencia,type='b',pch=1,lty=2,col='grey50')
    graphics::legend('topleft',c('Sistema','Baseline','Identidad'),pch=c(16,1,NA),lty=1:3,col=c('black','grey50','grey60'),bty='n',text.col='black')
  }; dibujar2()
  writeLines(c('ETAPA 16 - TEST FINAL CONGELADO',paste('MD5 sistema:',hash_freeze),paste('MD5 manifiesto:',hash_manifiesto),
    'Solo sistema y baseline. Mismo test, politicas congeladas; sin aprendizaje ni seleccion.',
    'Se reconstruye elegibilidad retrospectiva con la regla aprobada y se comprueban IDs exactos.',
    'Cupo compartido por ambos hoteles; subgrupos evaluados con acciones ya tomadas, no se recalculan cupos.',
    'PR-AUC = average precision; precision indefinida sin alertas. ECE descriptivo dependiente de bins.',
    'Bootstrap pareado circular de 7 dias, 2000 replicas, sobre costos y acciones fijas; intervalos percentiles descriptivos.',
    'No incorpora incertidumbre de ajuste/seleccion ni garantiza cobertura con cambios temporales o dependencia no observada.',
    'Costo relativo simulado, no ahorro monetario ni efecto causal de contactar. No usar resultados para cambiar sistema.',
    'Dataset conocido historicamente; no constituye una validacion externa completamente ciega.',
    'El manifiesto y scripts 02/01 se registran aqui; no estaban todos incluidos en el hash de etapa 15.',
    '',capture.output(utils::sessionInfo())),file.path(salida,'11_registro_test.txt'))
  cat('\n[OK] Solo sistema congelado y baseline | Cupos diarios respetados.\n')
  print(mt[,c('rol','modelo','n','positivos','roc_auc','pr_auc','log_loss','brier','acciones','tp','fp','fn','tn','precision','recall','f1','costo')],row.names=FALSE,digits=6)
  cat('\nComparacion final de costo y calidad probabilistica:\n'); print(dif,row.names=FALSE,digits=6)
  cat('\nSubgrupos (acciones de la politica global):\n')
  print(sg[,c('rol','grupo','n','positivos','acciones','tp','fp','fn','precision','recall','costo_por_1000')],row.names=FALSE,digits=6)
  cat('\nIncertidumbre descriptiva por bloques de dias:\n'); print(inc,row.names=FALSE,digits=6)
  cat('\n[OK] Archivos en resultados/test_final | Figuras en figuras/test_final\n')
  cat('TEST FINAL COMPLETADO. Sistema sin cambios. Pendiente interpretacion.\n')
  invisible(list(metricas=mt,comparacion=dif,subgrupos=sg,incertidumbre=inc))
}

if(isTRUE(getOption('hotel.ejecutar_16',TRUE))) hotel_ejecutar_16()
