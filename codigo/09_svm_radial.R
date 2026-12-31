# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 09: SVM radial (LIBSVM, C-classification) y Platt temporal.
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 15. Implementacion propia.
# No se consultan bloques externos de calibracion, politica ni test.

hotel_score_svm_radial <- function(modelo, x) {
  stopifnot(is.matrix(x), all(is.finite(x)))
  p <- stats::predict(modelo, x, decision.values=TRUE, probability=FALSE, na.action=stats::na.fail)
  d <- attr(p,'decision.values')
  stopifnot(is.matrix(d), nrow(d)==nrow(x), ncol(d)==1L)
  clases <- strsplit(colnames(d)[1L], '/', fixed=TRUE)[[1L]]
  stopifnot(length(clases)==2L, setequal(clases,c('0','1')))
  s <- as.numeric(d[,1L]); stopifnot(all(is.finite(s)))
  fuera <- abs(s)>1e-9
  stopifnot(all(as.character(p[fuera])==ifelse(s[fuera]>0,clases[1],clases[2])))
  if(clases[1]=='1') s else -s
}

hotel_platt_radial_ajustar <- function(s,y) {
  stopifnot(length(s)==length(y),all(is.finite(s)),all(y %in% c(0,1)),length(unique(y))==2L)
  centro <- mean(s); escala <- stats::sd(s); p0 <- mean(y)
  if(!is.finite(escala)||escala<1e-10) return(list(centro=centro,escala=1,a=stats::qlogis(p0),b=0))
  z <- (s-centro)/escala
  # Sigmoide monotonica; penalizacion numerica pequena en pendiente para
  # evitar divergencia. Intercepto libre. No se usan etiquetas externas.
  perdida <- function(b) {
    eta <- b[1]+b[2]*z
    mean(pmax(eta,0)+log1p(exp(-abs(eta)))-y*eta)+1e-6*b[2]^2/2
  }
  grad <- function(b) {r <- stats::plogis(b[1]+b[2]*z)-y; c(mean(r),mean(r*z)+1e-6*b[2])}
  m <- stats::optim(c(stats::qlogis(p0),0),perdida,grad,method='L-BFGS-B',lower=c(-Inf,0),control=list(maxit=1000))
  stopifnot(m$convergence==0L,all(is.finite(m$par)))
  list(centro=centro,escala=escala,a=m$par[1],b=m$par[2])
}
hotel_platt_radial_predecir <- function(m,s) {
  p <- stats::plogis(m$a+m$b*(s-m$centro)/m$escala)
  stopifnot(all(is.finite(p)),all(p>=0&p<=1)); p
}

hotel_ejecutar_09 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre el proyecto .Rproj primero.')
  verificar(requireNamespace('e1071',quietly=TRUE),'Falta e1071. Instala el paquete antes de ejecutar.')
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  rd <- 'resultados/particion/desarrollo.rds'
  rb <- 'resultados/preprocesamiento_baseline/05_baseline_folds.csv'
  ro <- 'resultados/preprocesamiento_baseline/07_baseline_oof.csv'
  verificar(all(file.exists(c(rp,rd,rb,ro,'codigo/05_preprocesamiento_baseline.R'))),'Faltan archivos de etapas 03 o 05.')
  e <- new.env(parent=globalenv()); anterior <- options(hotel.ejecutar_05=FALSE)
  on.exit(options(anterior),add=TRUE)
  source('codigo/05_preprocesamiento_baseline.R',local=e,encoding='UTF-8')
  obj <- readRDS(rp); dev <- readRDS(rd)
  verificar(identical(obj$md5_particion,unname(tools::md5sum(rd)))&&identical(obj$md5_csv,dev$md5_csv),'Particion distinta a la etapa 05.')
  # Solo se extrae el bloque de ajuste. No se examinan los otros bloques.
  ii <- dev$bloques$ajuste
  x <- dev$datos$predictores[ii,,drop=FALSE]; y <- dev$datos$respuesta[ii]
  meta <- dev$datos$metadatos[ii,,drop=FALSE]
  rm(dev)
  folds <- obj$folds; final <- obj$ajuste_final
  base <- utils::read.csv(rb,stringsAsFactors=FALSE); boof <- utils::read.csv(ro,stringsAsFactors=FALSE)
  verificar(identical(names(folds),paste0('Fold_',1:4))&&identical(as.character(base$fold),names(folds)), 'Folds distintos del baseline.')
  verificar(nrow(x)==38250L&&sum(y)==974L&&!anyDuplicated(meta$id_fila)&&identical(as.character(meta$id_fila),as.character(final$id)), 'Bloque de ajuste invalido.')
  verificar(nrow(boof)==26066L&&sum(boof$y)==736L&&!anyDuplicated(boof$id_fila),'OOF baseline invalido.')
  set.seed(obj$semilla)
  grilla <- expand.grid(C=c(.1,1), gamma=c(.01,.1))
  ids <- sprintf('SVM_radial_C%g_G%g',grilla$C,grilla$gamma)
  ajustar <- function(xx,yy,C,gamma) {
    verificar(is.matrix(xx)&&nrow(xx)==length(yy)&&all(is.finite(xx))&&setequal(unique(yy),c(0,1)),'Datos SVM invalidos.')
    # Sin escalamiento interno, CV aleatoria ni probabilidades internas.
    e1071::svm(x=xx,y=factor(yy,levels=c(0,1)),type='C-classification',
      kernel='radial',cost=C,gamma=gamma,scale=FALSE,probability=FALSE,
      cachesize=256,shrinking=TRUE,tolerance=.001,cross=0,na.action=stats::na.fail)
  }
  # Dos ventanas internas expansivas: cortes por dias distintos (50%,75%).
  # Reaprende preprocesamiento en cada ventana y purga etiquetas inmaduras.
  preparar_interno <- function(ent,limite,nombre) {
    pos <- match(ent$id,meta$id_fila)
    verificar(!anyNA(pos)&&!anyDuplicated(pos)&&identical(as.numeric(y[pos]),as.numeric(ent$y)), 'IDs internos invalidos.')
    verificar(all(meta$fecha_maduracion[pos]<limite)&&all(meta$fecha_corte[pos]<limite), 'Etiquetas externas no maduras.')
    dias <- sort(unique(meta$fecha_corte[pos])); nd <- length(dias)
    verificar(nd>=12L,'Muy pocos dias para Platt temporal.')
    cortes <- dias[1L+floor(nd*c(.5,.75))]
    ventanas <- vector('list',2L); controles <- vector('list',2L)
    for(j in 1:2) {
      inicio <- cortes[j]; fin <- if(j==1L)cortes[2L] else limite
      prev <- pos[meta$fecha_corte[pos]<inicio]
      tr <- prev[meta$fecha_maduracion[prev]<inicio]
      va <- pos[meta$fecha_corte[pos]>=inicio & meta$fecha_corte[pos]<fin]
      verificar(length(tr)>1L&&length(va)>1L&&setequal(unique(y[tr]),c(0,1))&&setequal(unique(y[va]),c(0,1)),paste('Ventana interna sin ambas clases:',nombre,j))
      verificar(!length(intersect(tr,va))&&max(meta$fecha_maduracion[tr])<min(meta$fecha_corte[va]),'Fuga temporal interna.')
      pre <- e$hotel_aprender_pre(x[tr,,drop=FALSE])
      a <- e$hotel_aplicar_pre(pre,x[tr,,drop=FALSE]); b <- e$hotel_aplicar_pre(pre,x[va,,drop=FALSE])
      ventanas[[j]] <- list(x=a$escalada,y=y[tr],nuevo=b$escalada,yv=y[va],id=meta$id_fila[va])
      controles[[j]] <- data.frame(fold=nombre,ventana=j,inicio=as.character(inicio),fin_exclusivo=as.character(fin),n_entrenamiento=length(tr),n_validacion=length(va),positivos=sum(y[va]),purgados=length(prev)-length(tr),max_maduracion_train=as.character(max(meta$fecha_maduracion[tr])))
    }
    verificar(!anyDuplicated(unlist(lapply(ventanas,function(v)v$id))), 'Validaciones internas solapadas.')
    list(ventanas=ventanas,control=do.call(rbind,controles))
  }
  aprender_platt <- function(interno,C,gamma) {
    s <- unlist(lapply(interno$ventanas,function(v)hotel_score_svm_radial(ajustar(v$x,v$y,C,gamma),v$nuevo)),use.names=FALSE)
    yy <- unlist(lapply(interno$ventanas,function(v)v$yv),use.names=FALSE)
    m <- hotel_platt_radial_ajustar(s,yy)
    list(platt=m,n=length(yy),positivos=sum(yy))
  }
  tablas <- list(); preds <- list(); control <- list(); diag <- list(); z <- 0L
  for(i in seq_along(folds)) {
    nombre <- names(folds)[i]; f <- folds[[i]]; tr <- f$entrenamiento; va <- f$validacion
    verificar(identical(colnames(tr$escalada),colnames(va$escalada))&&!length(intersect(tr$id,va$id)),'Matrices externas incompatibles.')
    b <- boof[boof$fold==nombre,,drop=FALSE]
    verificar(identical(as.character(b$id_fila),as.character(va$id))&&identical(as.numeric(b$y),as.numeric(va$y)),'Validacion diferente del baseline.')
    interno <- preparar_interno(tr,f$inicio_validacion,nombre); control[[i]] <- interno$control
    cat('Entrenando SVM radial en',nombre,'...\n'); flush.console()
    for(j in seq_len(nrow(grilla))) {
      inicio <- proc.time()[['elapsed']]; C <- grilla$C[j]; gamma <- grilla$gamma[j]
      cat("  C:",C,"| gamma:",gamma,"\n"); flush.console()
      pl <- aprender_platt(interno,C,gamma)
      modelo <- ajustar(tr$escalada,tr$y,C,gamma)
      s <- hotel_score_svm_radial(modelo,va$escalada); p <- hotel_platt_radial_predecir(pl$platt,s)
      mt <- e$hotel_metricas(va$y,p); z <- z+1L
      tablas[[z]] <- data.frame(configuracion=ids[j],modelo='SVM radial',C=C,gamma=gamma,fold=nombre,mt,delta_log_loss=mt$log_loss-base$log_loss[i],delta_pr_auc=mt$pr_auc-base$pr_auc[i])
      preds[[z]] <- data.frame(configuracion=ids[j],modelo='SVM radial',C=C,gamma=gamma,fold=nombre,id_fila=va$id,y=va$y,score=s,probabilidad=p,clase=as.integer(p>=.5))
      diag[[z]] <- data.frame(configuracion=ids[j],fold=nombre,C=C,gamma=gamma,n_sv=modelo$tot.nSV,n_platt=pl$n,positivos_platt=pl$positivos,pendiente_platt=pl$platt$b,intercepto_platt=pl$platt$a,score_sd=stats::sd(s),segundos=proc.time()[['elapsed']]-inicio)
    }
  }
  tabla <- do.call(rbind,tablas); pred <- do.call(rbind,preds); diagnosticos <- do.call(rbind,diag)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(ids,function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]; verificar(nrow(a)==4L,'Folds incompletos.')
    rr <- a[1,c('configuracion','modelo','C','gamma'),drop=FALSE]
    for(v in cols) {
      q <- a[[v]]; q <- q[is.finite(q)]; n <- length(q)
      rr[[paste0(v,'_media')]] <- if(n)mean(q)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1L)stats::sd(q)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }; rr
  }))
  verificar(nrow(resumen)==4L&&all(is.finite(resumen$log_loss_media)),'Grilla SVM incompleta.')
  resumen <- resumen[order(resumen$log_loss_media,resumen$C,resumen$gamma),,drop=FALSE]
  resumen$seleccionado <- seq_len(nrow(resumen))==1L; elegido <- resumen[1,,drop=FALSE]
  oof <- pred[pred$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(oof)==26066L&&sum(oof$y)==736L&&!anyDuplicated(oof$id_fila),'OOF seleccionado invalido.')
  # Repetir procedimiento interno en ajuste final. El Platt interno se
  # transfiere al SVM reajustado en todo ajuste; su estabilidad se revisara
  # en el bloque separado de calibracion mas adelante.
  interno <- preparar_interno(final,obj$fechas$inicio_calibracion,'Ajuste_final')
  control[[5]] <- interno$control
  pl <- aprender_platt(interno,elegido$C,elegido$gamma)
  modelo <- ajustar(final$escalada,final$y,elegido$C,elegido$gamma)
  carpeta <- 'resultados/svm_radial'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(do.call(rbind,control),'03_control_platt_temporal.csv'); exportar(diagnosticos,'04_diagnostico_svm.csv')
  exportar(oof,'05_svm_radial_oof.csv'); exportar(elegido,'06_configuracion_seleccionada.csv'); exportar(pred,'07_oof_todas_configuraciones.csv')
  saveRDS(list(motor='e1071_radial',modelo=modelo,platt=pl$platt,C=elegido$C,gamma=elegido$gamma,configuracion=elegido$configuracion,pre=final$pre,columnas=colnames(final$escalada),md5_preprocesamiento=unname(tools::md5sum(rp)),md5_csv=obj$md5_csv,semilla=obj$semilla,n_ajuste=length(final$y)),file.path(carpeta,'modelo_svm_radial.rds'))
  writeLines(c('ETAPA 09 - SVM RADIAL', 'LIBSVM C-classification, kernel RBF exp(-gamma*distancia^2); sin pesos ni remuestreo.', 'Grilla C: 0.1, 1; gamma: 0.01, 0.1. Seleccion por log-loss media; empate: menor C y gamma.', 'Platt interno monotonico con penalizacion numerica 1e-6 sobre pendiente estandarizada.', 'Dos ventanas internas por fechas (50% y 75% de dias), con purga de etiquetas no maduras y preprocesamiento propio.', 'Score orientado por primera clase del nombre de decision.values y control de signo contra prediccion del motor, sin usar etiquetas de validacion.', 'Se transfiere Platt interno al modelo reajustado en todo entrenamiento; puede haber cambio de escala de scores.', 'Bloque de calibracion externo, politica y test no evaluados. Umbral 0.5 provisional. Costo NA.', 'SD entre folds descriptiva. OOF de seleccion no constituye evaluacion independiente.', paste('Seleccion:',elegido$configuracion),paste('e1071:',utils::packageVersion('e1071')),'',capture.output(utils::sessionInfo())),file.path(carpeta,'08_registro_svm_radial.txt'))
  cat('\n[OK] 4 folds comunes | 4 configuraciones | 16 evaluaciones externas.\n')
  print(resumen[,c('configuracion','C','gamma','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=6)
  cat('Baseline: ROC-AUC',mean(base$roc_auc),'| PR-AUC',round(mean(base$pr_auc),6),'| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion SVM radial:',elegido$configuracion,'| C:',elegido$C,'| gamma:',elegido$gamma,'\n')
  cat('[OK] OOF seleccionadas:',nrow(oof),'| Positivos:',sum(oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Archivos en',carpeta,'\n')
  cat('SVM RADIAL COMPLETADA. Calibracion externa, politica y test sin evaluar.\n')
  invisible(resumen)
}
if(isTRUE(getOption('hotel.ejecutar_09',TRUE))) hotel_ejecutar_09()
