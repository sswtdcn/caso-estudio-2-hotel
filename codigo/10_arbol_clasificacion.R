# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 10: arbol CART, Gini y probabilidades por hoja.
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 16; implementacion propia.
# Solo utiliza matrices raw de etapa 05, sin reequilibrio ni test.
# Dependencia: rpart. Para cargar solo funciones, options(hotel.ejecutar_10=FALSE).

hotel_arbol_datos <- function(x, columnas) {
  stopifnot(is.matrix(x), nrow(x)>0L, all(is.finite(x)),
    identical(colnames(x), columnas), !anyDuplicated(columnas))
  d <- as.data.frame(x)
  names(d) <- make.names(columnas, unique=TRUE)
  stopifnot(!'respuesta_arbol' %in% names(d))
  d
}

hotel_arbol_ajustar <- function(x, y, cp) {
  stopifnot(nrow(x)==length(y), all(y %in% c(0,1)), all(c(0,1)%in%y))
  d <- hotel_arbol_datos(x,colnames(x))
  d$respuesta_arbol <- factor(y, levels=c(0,1), labels=c('Negativa','Positiva'))
  # Mantener controles originales; no usar la CV aleatoria interna de rpart.
  modelo <- rpart::rpart(respuesta_arbol~., data=d, method='class',
    parms=list(split='gini'), control=rpart::rpart.control(cp=cp,
      minsplit=20L,minbucket=7L,maxdepth=30L,xval=0L,
      maxsurrogate=0L,usesurrogate=0L), model=FALSE,x=FALSE,y=FALSE)
  list(modelo=modelo,columnas=colnames(x),prevalencia=mean(y))
}

hotel_prob_arbol <- function(ajuste, x, fuerza=10) {
  stopifnot(length(fuerza)==1L,is.finite(fuerza),fuerza>=0)
  d <- hotel_arbol_datos(x,ajuste$columnas)
  p <- stats::predict(ajuste$modelo,newdata=d,type='prob')
  a <- stats::predict(ajuste$modelo,newdata=d,type='matrix')
  # rpart documenta: clase predicha, conteos por clase, probabilidades.
  # Comprobar la correspondencia de los conteos con las probabilidades.
  stopifnot(is.matrix(p),is.matrix(a),nrow(p)==nrow(x),nrow(a)==nrow(x),
    identical(colnames(p),c('Negativa','Positiva')), ncol(a)>=5L)
  n <- a[,2L]+a[,3L]; pos <- a[,3L]; cruda <- as.numeric(p[,'Positiva'])
  stopifnot(all(is.finite(n)),all(n>0),all(pos>=0 & pos<=n),
    all(is.finite(cruda)),all(abs(cruda-pos/n)<1e-8))
  suavizada <- (pos+fuerza*ajuste$prevalencia)/(n+fuerza)
  stopifnot(all(suavizada>=0 & suavizada<=1))
  list(cruda=cruda,suavizada=as.numeric(suavizada),n_hoja=n)
}

hotel_ejecutar_10 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  verificar(requireNamespace('rpart',quietly=TRUE),'Falta rpart. Ejecuta install.packages("rpart").')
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
  cps <- c(0,0.0001,0.0005,0.001,0.005,0.01,0.02)
  variantes <- c('cruda','suavizada'); fuerza <- 10
  id_config <- function(cp,v) paste0('Arbol_cp',format(cp,scientific=FALSE,trim=TRUE), '_',v)
  validar <- function(d) verificar(is.matrix(d$raw)&&all(is.finite(d$raw))&&
    nrow(d$raw)==length(d$y)&&length(d$id)==length(d$y)&&all(d$y %in% c(0,1))&&
    all(c(0,1)%in%d$y)&&!anyDuplicated(d$id),'Matriz o etiquetas invalidas.')
  # Prueba sintetica: dos hojas puras; suavizado comprobable analiticamente.
  xs <- matrix(rep(c(0,1),each=30),ncol=1,dimnames=list(NULL,'x'))
  ys <- rep(c(0,1),each=30)
  pr <- hotel_prob_arbol(hotel_arbol_ajustar(xs,ys,0),xs[c(1,60),,drop=FALSE],fuerza)
  verificar(isTRUE(all.equal(pr$cruda,c(0,1)))&&
    isTRUE(all.equal(pr$suavizada,c(5/40,35/40)))&&all(pr$n_hoja==30), 'Fallo prueba sintetica de arbol.')
  # Prueba de un arbol sin divisiones (solo raiz).
  xr <- matrix(0,60,1,dimnames=list(NULL,'x'))
  pr0 <- hotel_prob_arbol(hotel_arbol_ajustar(xr,ys,0.02),xr[1:2,,drop=FALSE],fuerza)
  verificar(all(pr0$cruda==0.5)&&all(pr0$suavizada==0.5)&&all(pr0$n_hoja==60),'Fallo prueba de raiz.')
  tabla <- pred <- diag <- list(); z <- h <- 0L
  for(i in seq_along(folds)) {
    f <- folds[[i]]; tr <- f$entrenamiento; va <- f$validacion; nombre <- names(folds)[i]
    validar(tr); validar(va)
    verificar(identical(colnames(tr$raw),colnames(va$raw))&&!length(intersect(tr$id,va$id)), 'Solapamiento o columnas incompatibles.')
    bo <- boof[boof$fold==nombre,,drop=FALSE]
    verificar(identical(as.character(bo$id_fila),as.character(va$id))&&identical(as.numeric(bo$y),as.numeric(va$y)),'Validacion distinta de baseline.')
    cat('Entrenando arbol CART en',nombre,'...\n'); flush.console()
    for(cp in cps) {
      inicio <- proc.time()[['elapsed']]
      a <- hotel_arbol_ajustar(tr$raw,tr$y,cp)
      p <- hotel_prob_arbol(a,va$raw,fuerza)
      fr <- a$modelo$frame; hoja <- fr$var=='<leaf>'; h <- h+1L
      diag[[h]] <- data.frame(fold=nombre,cp=cp,nodos=nrow(fr),hojas=sum(hoja),
        profundidad=max(floor(log2(as.numeric(row.names(fr))))),
        minimo_n_hoja=min(fr$n[hoja]),raiz_sola=nrow(fr)==1L,
        probabilidades_cero=sum(p$cruda==0),probabilidades_uno=sum(p$cruda==1),
        segundos=proc.time()[['elapsed']]-inicio)
      for(v in variantes) {
        prob <- p[[v]]; mt <- e$hotel_metricas(va$y,prob); z <- z+1L
        id <- id_config(cp,v)
        tabla[[z]] <- data.frame(configuracion=id,modelo='Arbol',cp=cp,variante=v,fold=nombre,mt,
          delta_log_loss=mt$log_loss-base$log_loss[i],delta_pr_auc=mt$pr_auc-base$pr_auc[i])
        pred[[z]] <- data.frame(configuracion=id,modelo='Arbol',cp=cp,variante=v,fold=nombre,
          id_fila=va$id,y=va$y,probabilidad=prob,clase=as.integer(prob>=0.5))
      }
    }
  }
  tabla <- do.call(rbind,tabla); pred <- do.call(rbind,pred); diag <- do.call(rbind,diag)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(unique(tabla$configuracion),function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]
    verificar(nrow(a)==4L,'Configuracion con folds incompletos.')
    rr <- a[1,c('configuracion','modelo','cp','variante'),drop=FALSE]
    for(v in cols) {
      x <- a[[v]]; x <- x[is.finite(x)]; n <- length(x)
      rr[[paste0(v,'_media')]] <- if(n)mean(x)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1)stats::sd(x)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }
    rr$hojas_media <- mean(diag$hojas[diag$cp==rr$cp])
    rr
  }))
  # Mismo criterio anterior; empate exacto: menos hojas, mayor cp, cruda.
  resumen <- resumen[order(resumen$log_loss_media,resumen$hojas_media,-resumen$cp,resumen$variante!='cruda'),,drop=FALSE]
  verificar(nrow(resumen)==14L&&nrow(tabla)==56L&&nrow(diag)==28L&&all(is.finite(resumen$log_loss_media)),'Grilla incompleta.')
  resumen$seleccionado <- seq_len(nrow(resumen))==1L; elegido <- resumen[1,,drop=FALSE]
  oof <- pred[pred$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(oof)==26066L&&sum(oof$y)==736L&&!anyDuplicated(oof$id_fila),'OOF seleccionado incompleto.')
  validar(final)
  a <- hotel_arbol_ajustar(final$raw,final$y,elegido$cp)
  fr <- a$modelo$frame; hojas <- fr$var=='<leaf>'
  mapa <- setNames(a$columnas,make.names(a$columnas,unique=TRUE))
  variable <- as.character(fr$var); variable[!hojas] <- unname(mapa[variable[!hojas]])
  verificar(!anyNA(variable),'No se pudo reconstruir el nombre original de una variable.')
  n <- fr$yval2[,2]+fr$yval2[,3]; pos <- fr$yval2[,3]
  nodos <- data.frame(nodo=as.integer(row.names(fr)),variable=variable,es_hoja=hojas,n=n,positivos=pos,
    p_cruda=pos/n,p_suavizada=(pos+fuerza*a$prevalencia)/(n+fuerza))
  carpeta <- 'resultados/arbol'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(diag,'03_diagnostico_arbol.csv'); exportar(oof,'04_arbol_oof.csv')
  exportar(elegido,'05_configuracion_seleccionada.csv'); exportar(pred,'06_oof_todas_configuraciones.csv')
  exportar(nodos,'07_nodos_arbol_final.csv')
  writeLines(capture.output(print(a$modelo)),file.path(carpeta,'08_reglas_arbol_final.txt'))
  saveRDS(list(motor='rpart',configuracion=elegido$configuracion,cp=elegido$cp,
    variante=elegido$variante,fuerza=fuerza,pre=final$pre,columnas=a$columnas,
    modelo=a$modelo,prevalencia=a$prevalencia,n_ajuste=length(final$y),
    md5_preprocesamiento=unname(tools::md5sum(rp)),md5_csv=obj$md5_csv,semilla=obj$semilla),file.path(carpeta,'modelo_arbol.rds'))
  writeLines(c('ETAPA 10 - ARBOL DE CLASIFICACION CART',
    'Matrices raw de etapa 05. Cuatro folds comunes. Sin reequilibrio ni CV aleatoria interna.',
    'Gini, minsplit=20, minbucket=7, maxdepth=30; sin sustitutos porque las matrices no tienen NA.',
    'Grilla original mas cp=0 y cp=0.0001. Se permite un arbol con solo raiz; no se fuerza una division.',
    'Probabilidad cruda de hoja y suavizada: (positivos hoja + 10 * prevalencia entrenamiento)/(n hoja + 10).',
    'Suavizado no es calibracion final. Seleccion por log-loss medio; empate exacto: menos hojas, mayor cp, cruda.',
    'PR-AUC=average precision, umbral 0.5 provisional, costo NA. SD descriptiva entre folds.',
    'No se predice calibracion externa, politica ni test.',
    paste('Seleccion:',elegido$configuracion),paste('rpart:',as.character(utils::packageVersion('rpart'))),
    paste('MD5 preprocesamiento:',unname(tools::md5sum(rp))), '',capture.output(utils::sessionInfo())),file.path(carpeta,'09_registro_arbol.txt'))
  cat('\n[OK] 4 folds comunes | 14 configuraciones | 56 evaluaciones | 28 arboles.\n')
  print(resumen[,c('configuracion','cp','variante','hojas_media','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=6)
  cat('Baseline: ROC-AUC',round(mean(base$roc_auc),6),'| PR-AUC',round(mean(base$pr_auc),6),'| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion arbol:',elegido$configuracion,'| cp:',elegido$cp,'| variante:',elegido$variante,'\n')
  cat('[OK] OOF seleccionadas:',nrow(oof),'| Positivos:',sum(oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Hojas:',sum(hojas),'| Profundidad:',max(floor(log2(as.numeric(row.names(fr))))),'\n')
  cat('[OK] Archivos en',carpeta,'\n')
  cat('ARBOL COMPLETADO. Calibracion externa, politica y test sin evaluar.\n')
  invisible(resumen)
}

if(isTRUE(getOption('hotel.ejecutar_10',TRUE))) hotel_ejecutar_10()
