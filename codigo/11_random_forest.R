# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 11: Random Forest probabilistico (ranger).
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 17; implementacion propia.
# Solo matrices raw de etapa 05. Sin calibracion, politica ni test.
# Para cargar solo funciones: options(hotel.ejecutar_11=FALSE).

hotel_rf_datos <- function(x, columnas) {
  stopifnot(is.matrix(x), nrow(x)>0L, all(is.finite(x)),
    identical(colnames(x),columnas), !anyDuplicated(columnas))
  d <- as.data.frame(x)
  names(d) <- make.names(columnas,unique=TRUE)
  d
}

hotel_rf_mtry <- function(regla,p) {
  stopifnot(length(p)==1L,p>=1L)
  n <- switch(regla, raiz=sqrt(p), tercio=p/3, mitad=p/2,
    stop('Regla mtry desconocida.'))
  as.integer(max(1,min(p,round(n))))
}

hotel_rf_ajustar <- function(x,y,regla,min_nodo,semilla,n_arboles=500L) {
  stopifnot(nrow(x)==length(y),all(y %in% c(0,1)),all(c(0,1)%in%y))
  d <- hotel_rf_datos(x,colnames(x)); m <- hotel_rf_mtry(regla,ncol(x))
  # min.node.size es el minimo para intentar dividir, no el minimo de hoja.
  modelo <- ranger::ranger(x=d,y=factor(y,levels=c(0,1),labels=c('Negativa','Positiva')),
    probability=TRUE,num.trees=n_arboles,mtry=m,min.node.size=min_nodo,
    splitrule='gini',replace=TRUE,sample.fraction=1,importance='none',
    write.forest=TRUE,oob.error=TRUE,num.threads=2L,seed=as.integer(semilla),verbose=FALSE)
  stopifnot(modelo$num.trees==n_arboles,modelo$mtry==m,
    is.finite(modelo$prediction.error))
  list(modelo=modelo,columnas=colnames(x),mtry=m,regla_mtry=regla,
    min_nodo=min_nodo,n_arboles=n_arboles)
}

hotel_prob_rf <- function(ajuste,x) {
  d <- hotel_rf_datos(x,ajuste$columnas)
  p <- stats::predict(ajuste$modelo,data=d,num.threads=2L)$predictions
  stopifnot(is.matrix(p),nrow(p)==nrow(x),ncol(p)==2L,
    setequal(colnames(p),c('Negativa','Positiva')),all(is.finite(p)),
    all(p>=0 & p<=1),all(abs(rowSums(p)-1)<1e-8))
  as.numeric(p[,'Positiva'])
}

hotel_ejecutar_11 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  verificar(requireNamespace('ranger',quietly=TRUE),'Falta ranger. Ejecuta install.packages("ranger").')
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
  set.seed(obj$semilla)
  reglas <- c('raiz','tercio','mitad'); nodos <- c(5L,15L); n_arboles <- 500L
  grilla <- expand.grid(regla_mtry=reglas,min_nodo=nodos,stringsAsFactors=FALSE)
  grilla$configuracion <- paste0('RF_',grilla$regla_mtry,'_n',grilla$min_nodo)
  validar <- function(d) verificar(is.matrix(d$raw)&&all(is.finite(d$raw))&&
    nrow(d$raw)==length(d$y)&&length(d$id)==length(d$y)&&all(d$y %in% c(0,1))&&
    all(c(0,1)%in%d$y)&&!anyDuplicated(d$id),'Matriz o etiquetas invalidas.')
  # Prueba sintetica de orientacion y rango de probabilidades.
  xs <- matrix(rep(c(0,1),each=50),ncol=1,dimnames=list(NULL,'x'))
  ys <- rep(c(0,1),each=50)
  ps <- hotel_prob_rf(hotel_rf_ajustar(xs,ys,'raiz',5L,obj$semilla,50L),xs[c(1,100),,drop=FALSE])
  verificar(ps[1]<ps[2]&&all(ps>=0 & ps<=1),'Fallo prueba sintetica Random Forest.')
  tabla <- pred <- diag <- list(); z <- 0L
  for(i in seq_along(folds)) {
    f <- folds[[i]]; tr <- f$entrenamiento; va <- f$validacion; nombre <- names(folds)[i]
    validar(tr); validar(va)
    verificar(identical(colnames(tr$raw),colnames(va$raw))&&!length(intersect(tr$id,va$id)), 'Solapamiento o columnas incompatibles.')
    bo <- boof[boof$fold==nombre,,drop=FALSE]
    verificar(identical(as.character(bo$id_fila),as.character(va$id))&&identical(as.numeric(bo$y),as.numeric(va$y)),'Validacion distinta de baseline.')
    cat('Entrenando Random Forest en',nombre,'...\n'); flush.console()
    for(j in seq_len(nrow(grilla))) {
      g <- grilla[j,,drop=FALSE]; inicio <- proc.time()[['elapsed']]
      # Semilla comun dentro de cada fold, distinta entre folds.
      sem <- as.integer(obj$semilla+i)
      a <- hotel_rf_ajustar(tr$raw,tr$y,g$regla_mtry,g$min_nodo,sem,n_arboles)
      p <- hotel_prob_rf(a,va$raw); mt <- e$hotel_metricas(va$y,p); z <- z+1L
      tabla[[z]] <- data.frame(configuracion=g$configuracion,modelo='RandomForest',
        regla_mtry=g$regla_mtry,mtry=a$mtry,min_nodo=g$min_nodo,fold=nombre,mt,
        delta_log_loss=mt$log_loss-base$log_loss[i],delta_pr_auc=mt$pr_auc-base$pr_auc[i])
      pred[[z]] <- data.frame(configuracion=g$configuracion,modelo='RandomForest',fold=nombre,
        id_fila=va$id,y=va$y,probabilidad=p,clase=as.integer(p>=0.5))
      diag[[z]] <- data.frame(configuracion=g$configuracion,fold=nombre,columnas=ncol(tr$raw),
        mtry=a$mtry,min_nodo=g$min_nodo,arboles=n_arboles,semilla=sem,
        brier_oob=a$modelo$prediction.error,probabilidades_cero=sum(p==0),
        probabilidades_uno=sum(p==1),segundos=proc.time()[['elapsed']]-inicio)
      cat('  ',g$configuracion,'| mtry:',a$mtry,'| segundos:',round(diag[[z]]$segundos,1),'\n'); flush.console()
    }
  }
  tabla <- do.call(rbind,tabla); pred <- do.call(rbind,pred); diag <- do.call(rbind,diag)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','especificidad','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(grilla$configuracion,function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]
    verificar(nrow(a)==4L,'Configuracion con folds incompletos.')
    rr <- a[1,c('configuracion','modelo','regla_mtry','min_nodo'),drop=FALSE]
    rr$mtry_min <- min(a$mtry); rr$mtry_max <- max(a$mtry)
    for(v in cols) {
      x <- a[[v]]; x <- x[is.finite(x)]; n <- length(x)
      rr[[paste0(v,'_media')]] <- if(n)mean(x)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1)stats::sd(x)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }
    rr
  }))
  # Empates exactos: mayor min_nodo, menor mtry maximo, identificador.
  resumen <- resumen[order(resumen$log_loss_media,-resumen$min_nodo,
    resumen$mtry_max,resumen$configuracion),,drop=FALSE]
  verificar(nrow(resumen)==6L&&nrow(tabla)==24L&&nrow(diag)==24L&&all(is.finite(resumen$log_loss_media)),'Grilla incompleta.')
  resumen$seleccionado <- seq_len(nrow(resumen))==1L; elegido <- resumen[1,,drop=FALSE]
  oof <- pred[pred$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(oof)==26066L&&sum(oof$y)==736L&&!anyDuplicated(oof$id_fila),'OOF seleccionado incompleto.')
  validar(final)
  cat('Reajustando configuracion seleccionada con el bloque de ajuste...\n'); flush.console()
  a <- hotel_rf_ajustar(final$raw,final$y,elegido$regla_mtry,elegido$min_nodo,
    as.integer(obj$semilla+5L),n_arboles)
  carpeta <- 'resultados/random_forest'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(diag,'03_diagnostico_rf.csv'); exportar(oof,'04_random_forest_oof.csv')
  exportar(elegido,'05_configuracion_seleccionada.csv'); exportar(pred,'06_oof_todas_configuraciones.csv')
  exportar(data.frame(configuracion=elegido$configuracion,regla_mtry=elegido$regla_mtry,
    mtry=a$mtry,min_nodo=a$min_nodo,arboles=n_arboles,n_ajuste=length(final$y),
    brier_oob=a$modelo$prediction.error,semilla=obj$semilla+5L),'07_ajuste_final.csv')
  saveRDS(list(motor='ranger',configuracion=elegido$configuracion,regla_mtry=a$regla_mtry,
    mtry=a$mtry,min_nodo=a$min_nodo,n_arboles=n_arboles,pre=final$pre,columnas=a$columnas,
    modelo=a$modelo,n_ajuste=length(final$y),md5_preprocesamiento=unname(tools::md5sum(rp)),
    md5_csv=obj$md5_csv,semilla=obj$semilla),file.path(carpeta,'modelo_random_forest.rds'))
  writeLines(c('ETAPA 11 - RANDOM FOREST PROBABILISTICO',
    'Matrices raw de etapa 05. Cuatro folds comunes. Sin reequilibrio.',
    '500 arboles en todas las configuraciones y ajuste final; bootstrap con reemplazo, Gini.',
    'mtry depende del numero de columnas de entrenamiento: raiz(p), p/3, p/2, redondeados.',
    'min.node.size=5 o 15 es el minimo para intentar dividir, no el minimo de hoja.',
    'Probabilidad = promedio de probabilidades por arbol. Sin calibracion externa.',
    'OOB Brier es diagnostico interno, no criterio de seleccion ni estimacion temporal independiente.',
    'Seleccion por log-loss medio. PR-AUC=average precision; umbral 0.5 provisional; costo NA.',
    'SD descriptiva entre folds. No se consulta calibracion, politica ni test.',
    paste('ranger:',as.character(utils::packageVersion('ranger'))),'',capture.output(utils::sessionInfo())),
    file.path(carpeta,'08_registro_random_forest.txt'))
  cat('\n[OK] 4 folds comunes | 6 configuraciones | 24 evaluaciones.\n')
  print(resumen[,c('configuracion','mtry_min','mtry_max','min_nodo','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=7)
  cat('Baseline: ROC-AUC',mean(base$roc_auc),'| PR-AUC',round(mean(base$pr_auc),6),'| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion Random Forest:',elegido$configuracion,'| mtry final:',a$mtry,'| min.node.size:',a$min_nodo,'\n')
  cat('[OK] OOF seleccionadas:',nrow(oof),'| Positivos:',sum(oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Arboles:',a$n_arboles,'| Archivos en',carpeta,'\n')
  cat('RANDOM FOREST COMPLETADO. Calibracion externa, politica y test sin evaluar.\n')
  invisible(elegido)
}

if(isTRUE(getOption('hotel.ejecutar_11',TRUE))) hotel_ejecutar_11()
