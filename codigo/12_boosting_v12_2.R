# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 12.2: XGBoost binario. Correccion de coincidencia parcial en R. Antecedente: Grupo 8, Trabajo R Est.R, etapa XGBoost.
# Solo matrices raw de etapa 05. No consulta calibracion, politica ni test.
# Para cargar funciones sin ejecutar: options(hotel.ejecutar_12=FALSE).

hotel_xgb_matriz <- function(x,columnas,y=NULL) {
  stopifnot(is.matrix(x),nrow(x)>0L,all(is.finite(x)),
    identical(colnames(x),columnas),!anyDuplicated(columnas))
  # Nombres seguros para el motor, sin modificar valores ni orden.
  colnames(x) <- make.names(columnas,unique=TRUE)
  if(is.null(y)) return(xgboost::xgb.DMatrix(x,nthread=2L))
  stopifnot(length(y)==nrow(x),all(y %in% c(0,1)))
  xgboost::xgb.DMatrix(x,label=as.numeric(y),nthread=2L)
}

hotel_xgb_ajustar <- function(x,y,max_depth,eta,nrounds,semilla) {
  stopifnot(all(c(0,1)%in%y),length(y)==nrow(x))
  columnas <- colnames(x)
  d <- hotel_xgb_matriz(x,columnas,y)
  # Intercepto inicial basado solo en el entrenamiento. Semilla de R.
  set.seed(as.integer(semilla))
  params <- list(objective='binary:logistic',eval_metric='logloss',
    booster='gbtree',tree_method='hist',max_depth=as.integer(max_depth),eta=eta,
    subsample=0.8,colsample_bytree=0.8,min_child_weight=1,gamma=0,
    lambda=1,alpha=0,nthread=2L,base_score=mean(y),verbosity=0)
  # Entrenamientos separados por nrounds para evitar diferencias de API
  # de prediccion parcial entre versiones. No hay early stopping externo.
  modelo <- xgboost::xgb.train(params=params,data=d,nrounds=as.integer(nrounds),verbose=0)
  list(modelo=modelo,columnas=columnas,params=params,nrounds=as.integer(nrounds))
}

hotel_prob_xgb <- function(ajuste,x) {
  d <- hotel_xgb_matriz(x,ajuste[["columnas", exact=TRUE]])
  # Usar coincidencia exacta: $modelo tambien coincide con $modelo_bytes.
  modelo <- ajuste[["modelo", exact=TRUE]]
  if (is.null(modelo)) {
    bytes <- ajuste[["modelo_bytes", exact=TRUE]]
    if (!is.raw(bytes) || length(bytes)==0L)
      stop("Faltan los bytes nativos del modelo XGBoost.", call.=FALSE)
    modelo <- xgboost::xgb.load.raw(bytes)
  }
  if (!inherits(modelo, "xgb.Booster"))
    stop("Se esperaba un objeto xgb.Booster restaurado.", call.=FALSE)
  p <- as.numeric(stats::predict(modelo,d))
  stopifnot(length(p)==nrow(x),all(is.finite(p)),all(p>=0 & p<=1))
  p
}

hotel_ejecutar_12 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  verificar(requireNamespace('xgboost',quietly=TRUE),'Falta xgboost. Ejecuta install.packages("xgboost").')
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  rb <- 'resultados/preprocesamiento_baseline/05_baseline_folds.csv'
  ro <- 'resultados/preprocesamiento_baseline/07_baseline_oof.csv'
  verificar(all(file.exists(c(rp,rb,ro,'codigo/05_preprocesamiento_baseline.R'))),'Faltan archivos de etapa 05.')
  e <- new.env(parent=globalenv()); anterior <- options(hotel.ejecutar_05=FALSE)
  on.exit(options(anterior),add=TRUE)
  source('codigo/05_preprocesamiento_baseline.R',local=e,encoding='UTF-8')
  obj <- readRDS(rp); base <- utils::read.csv(rb,stringsAsFactors=FALSE)
  boof <- utils::read.csv(ro,stringsAsFactors=FALSE)
  folds <- obj$folds; final <- obj$ajuste_final
  verificar(identical(names(folds),paste0('Fold_',1:4))&&identical(as.character(base$fold),names(folds)), 'Folds distintos de baseline.')
  verificar(nrow(boof)==26066L&&sum(boof$y)==736L&&!anyDuplicated(boof$id_fila),'OOF de baseline invalido.')
  verificar(nrow(final$raw)==38250L&&sum(final$y)==974L&&!anyDuplicated(final$id),'Ajuste final invalido.')
  # Grilla original: profundidad 3/6, eta .03/.10, 100/300/500 rondas.
  # Se agrega profundidad 1 para evaluar un ensamble mas conservador.
  grilla <- expand.grid(max_depth=c(1L,3L,6L),eta=c(.03,.1),nrounds=c(100L,300L,500L),stringsAsFactors=FALSE)
  grilla$configuracion <- paste0('XGB_d',grilla$max_depth,'_eta',grilla$eta,'_r',grilla$nrounds)
  validar <- function(d) verificar(is.matrix(d$raw)&&all(is.finite(d$raw))&&
    nrow(d$raw)==length(d$y)&&length(d$id)==length(d$y)&&all(d$y %in% c(0,1))&&
    all(c(0,1)%in%d$y)&&!anyDuplicated(d$id),'Matriz o etiquetas invalidas.')
  # Prueba sintetica: orientacion de clase positiva y serializacion nativa.
  xs <- matrix(rep(c(0,1),each=100),ncol=1,dimnames=list(NULL,'x'))
  ys <- rep(c(0,1),each=100)
  as <- hotel_xgb_ajustar(xs,ys,1L,.1,30L,obj$semilla)
  xx <- xs[c(1,200),,drop=FALSE]; ps <- hotel_prob_xgb(as,xx)
  prueba <- list(columnas=as$columnas,modelo_bytes=xgboost::xgb.save.raw(as$modelo))
  verificar(ps[1]<ps[2]&&isTRUE(all.equal(ps,hotel_prob_xgb(prueba,xx),tolerance=1e-8)),'Fallo prueba sintetica XGBoost.')
  cat('[OK] Prueba sintetica de prediccion y restauracion XGBoost superada.\n'); flush.console()
  tabla <- pred <- diag <- list(); z <- 0L
  for(i in seq_along(folds)) {
    f <- folds[[i]]; tr <- f$entrenamiento; va <- f$validacion; nombre <- names(folds)[i]
    validar(tr); validar(va)
    verificar(identical(colnames(tr$raw),colnames(va$raw))&&!length(intersect(tr$id,va$id)), 'Solapamiento o columnas incompatibles.')
    bo <- boof[boof$fold==nombre,,drop=FALSE]
    verificar(identical(as.character(bo$id_fila),as.character(va$id))&&identical(as.numeric(bo$y),as.numeric(va$y)),'Validacion distinta de baseline.')
    cat('Entrenando XGBoost en',nombre,'...\n'); flush.console()
    for(j in seq_len(nrow(grilla))) {
      g <- grilla[j,,drop=FALSE]; inicio <- proc.time()[['elapsed']]
      sem <- as.integer(obj$semilla+i)
      a <- hotel_xgb_ajustar(tr$raw,tr$y,g$max_depth,g$eta,g$nrounds,sem)
      p <- hotel_prob_xgb(a,va$raw); mt <- e$hotel_metricas(va$y,p); z <- z+1L
      tabla[[z]] <- data.frame(configuracion=g$configuracion,modelo='XGBoost',
        max_depth=g$max_depth,eta=g$eta,nrounds=g$nrounds,fold=nombre,mt,
        delta_log_loss=mt$log_loss-base$log_loss[i],delta_pr_auc=mt$pr_auc-base$pr_auc[i])
      pred[[z]] <- data.frame(configuracion=g$configuracion,modelo='XGBoost',fold=nombre,
        id_fila=va$id,y=va$y,probabilidad=p,clase=as.integer(p>=0.5))
      diag[[z]] <- data.frame(configuracion=g$configuracion,fold=nombre,columnas=ncol(tr$raw),
        max_depth=g$max_depth,eta=g$eta,nrounds=g$nrounds,semilla=sem,
        prob_min=min(p),prob_max=max(p),probabilidades_cero=sum(p==0),probabilidades_uno=sum(p==1),
        segundos=proc.time()[['elapsed']]-inicio)
      cat('  ',g$configuracion,'| segundos:',round(diag[[z]]$segundos,1),'\n'); flush.console()
    }
  }
  tabla <- do.call(rbind,tabla); pred <- do.call(rbind,pred); diag <- do.call(rbind,diag)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','especificidad','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(grilla$configuracion,function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]
    verificar(nrow(a)==4L&&setequal(a$fold,names(folds)),'Configuracion con folds incompletos.')
    rr <- a[1,c('configuracion','modelo','max_depth','eta','nrounds'),drop=FALSE]
    for(v in cols) {
      x <- a[[v]]; x <- x[is.finite(x)]; n <- length(x)
      rr[[paste0(v,'_media')]] <- if(n)mean(x)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1)stats::sd(x)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }
    rr
  }))
  # Empates exactos: menor profundidad, menos rondas, menor eta.
  resumen <- resumen[order(resumen$log_loss_media,resumen$max_depth,resumen$nrounds,resumen$eta,resumen$configuracion),,drop=FALSE]
  verificar(nrow(resumen)==18L&&nrow(tabla)==72L&&nrow(diag)==72L&&all(is.finite(resumen$log_loss_media)),'Grilla incompleta.')
  resumen$seleccionado <- seq_len(nrow(resumen))==1L; elegido <- resumen[1,,drop=FALSE]
  oof <- pred[pred$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(oof)==26066L&&sum(oof$y)==736L&&!anyDuplicated(oof$id_fila),'OOF seleccionado incompleto.')
  validar(final)
  cat('Reajustando XGBoost seleccionado con el bloque de ajuste...\n'); flush.console()
  a <- hotel_xgb_ajustar(final$raw,final$y,elegido$max_depth,elegido$eta,elegido$nrounds,obj$semilla+5L)
  carpeta <- 'resultados/boosting'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(diag,'03_diagnostico_xgb.csv'); exportar(oof,'04_boosting_oof.csv')
  exportar(elegido,'05_configuracion_seleccionada.csv'); exportar(pred,'06_oof_todas_configuraciones.csv')
  exportar(data.frame(configuracion=elegido$configuracion,max_depth=elegido$max_depth,eta=elegido$eta,
    nrounds=elegido$nrounds,n_ajuste=length(final$y),semilla=obj$semilla+5L),'07_ajuste_final.csv')
  # Guardar bytes nativos, no un puntero externo de R; verificar restauracion.
  objeto <- list(motor='xgboost',configuracion=elegido$configuracion,max_depth=elegido$max_depth,
    eta=elegido$eta,nrounds=elegido$nrounds,pre=final$pre,columnas=a$columnas,
    params=a$params,modelo_bytes=xgboost::xgb.save.raw(a$modelo),n_ajuste=length(final$y),
    md5_preprocesamiento=unname(tools::md5sum(rp)),md5_csv=obj$md5_csv,semilla=obj$semilla)
  saveRDS(objeto,file.path(carpeta,'modelo_boosting.rds'))
  xpr <- final$raw[seq_len(10L),,drop=FALSE]
  verificar(isTRUE(all.equal(hotel_prob_xgb(a,xpr),hotel_prob_xgb(readRDS(file.path(carpeta,'modelo_boosting.rds')),xpr),tolerance=1e-8)), 'Fallo restauracion del modelo final.')
  writeLines(c('ETAPA 12 - XGBOOST BINARIO',
    'Matrices raw de etapa 05. Cuatro folds comunes. Sin reequilibrio.',
    'Grilla: profundidad 1/3/6, eta .03/.10, rondas 100/300/500. 72 entrenamientos externos.',
    'Cada cantidad de rondas se entrena por separado. No early stopping externo.',
    'Objetivo binary:logistic, tree_method hist, subsample .8, colsample_bytree .8, lambda 1, alpha 0.',
    'base_score = prevalencia del entrenamiento. Sin calibracion externa.',
    'Seleccion por log-loss medio; desempate por menor profundidad, rondas y eta.',
    'PR-AUC=average precision; umbral 0.5 provisional; costo NA.',
    'SD descriptiva entre folds. No se consulta calibracion, politica ni test.',
    'Modelo guardado en bytes nativos mediante xgb.save.raw y restaurado con xgb.load.raw.',
    'Version 12.2: extraccion exacta de modelo y modelo_bytes; control de clase xgb.Booster.',
    paste('xgboost:',as.character(utils::packageVersion('xgboost'))),'',capture.output(utils::sessionInfo())),
    file.path(carpeta,'08_registro_boosting.txt'))
  cat('\n[OK] 4 folds comunes | 18 configuraciones | 72 evaluaciones.\n')
  print(resumen[,c('configuracion','max_depth','eta','nrounds','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=7)
  cat('Baseline: ROC-AUC',mean(base$roc_auc),'| PR-AUC',round(mean(base$pr_auc),6),'| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion XGBoost:',elegido$configuracion,'| profundidad:',elegido$max_depth,'| eta:',elegido$eta,'| rondas:',elegido$nrounds,'\n')
  cat('[OK] OOF seleccionadas:',nrow(oof),'| Positivos:',sum(oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Archivos en',carpeta,'\n')
  cat('XGBOOST COMPLETADO. Calibracion externa, politica y test sin evaluar.\n')
  invisible(elegido)
}

if(isTRUE(getOption('hotel.ejecutar_12',TRUE))) {
  cat('XGBOOST - VERSION CORREGIDA 12.2\n'); flush.console()
  hotel_ejecutar_12()
}
