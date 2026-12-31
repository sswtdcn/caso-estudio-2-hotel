# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 07: KNN euclideo, voto uniforme y variante con suavizado de probabilidades.
# Referencia: Grupo 8, Trabajo R Est.R, etapa 13; guia Unidad 3, F6.
# Usa exclusivamente el ajuste y los cuatro folds de etapa 05.
# Dependencia: FNN (instalar una vez). No se consulta calibracion, politica o test.

# Devuelve probabilidades para todos los k con una busqueda por bloque.
# Si hay empate en la distancia del k-esimo vecino, se incluyen TODOS los
# vecinos empatados, aunque el numero efectivo de vecinos exceda k.
# Tolerancia numerica: 1e-10 * max(1, distancia de corte).
# Si la busqueda acotada no alcanza a recuperar el grupo de empate, se
# recalculan todas las distancias de esa fila, sin aproximar vecinos.
hotel_prob_knn <- function(x, y, nuevo, ks, fuerza = 10, bloque = 256L) {
  stopifnot(is.matrix(x), is.matrix(nuevo), nrow(x)==length(y),
    nrow(nuevo)>0L, identical(colnames(x),colnames(nuevo)),
    all(is.finite(x)),all(is.finite(nuevo)),all(y %in% c(0,1)),
    all(ks>=1),all(ks==as.integer(ks)),max(ks)<nrow(x),
    is.finite(fuerza),fuerza>=0)
  p0 <- mean(y); n <- nrow(nuevo); nk <- length(ks)
  voto <- efectivo <- matrix(NA_real_,n,nk,dimnames=list(NULL,as.character(ks)))
  n_ampliadas <- 0L; km <- max(ks)
  for (ini in seq.int(1L,n,by=bloque)) {
    ii <- ini:min(n,ini+bloque-1L)
    nn <- FNN::get.knnx(data=x,query=nuevo[ii,,drop=FALSE],k=km+1L,algorithm='kd_tree')
    stopifnot(all(is.finite(nn$nn.dist)),all(nn$nn.index>=1L),all(nn$nn.index<=nrow(x)))
    for (j in seq_along(ii)) {
      d <- nn$nn.dist[j,]; id <- nn$nn.index[j,]
      # Orden explicito por distancia; los empates se incluyen en conjunto.
      o <- order(d,id); d <- d[o]; id <- id[o]
      corte <- d[km]; tol <- 1e-10*max(1,corte)
      if (d[km+1L]<=corte+tol) {
        d <- sqrt(rowSums(sweep(x,2L,nuevo[ii[j],],FUN='-')^2))
        id <- order(d); d <- d[id]; n_ampliadas <- n_ampliadas+1L
      }
      # Si hubo ampliacion, d contiene todos los vecinos; si no, el
      # vecino km+1 certifica que no faltan empates para ningun k.
      nvec <- vapply(ks,function(k) as.integer(sum(d<=d[k]+1e-10*max(1,d[k]))),integer(1))
      ac <- cumsum(y[id]); efectivo[ii[j],] <- nvec
      voto[ii[j],] <- ac[nvec]/nvec
    }
  }
  suav <- (voto*efectivo+fuerza*p0)/(efectivo+fuerza)
  stopifnot(all(is.finite(voto)),all(voto>=0&voto<=1),all(suav>=0&suav<=1),
    all(sweep(efectivo,2L,ks,FUN='-')>=0))
  list(cruda=voto,suavizada=suav,n_efectivo=efectivo,n_ampliadas=n_ampliadas)
}

hotel_ejecutar_07 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  verificar(requireNamespace('FNN',quietly=TRUE),'Falta FNN. Ejecuta install.packages("FNN").')
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  rb <- 'resultados/preprocesamiento_baseline/05_baseline_folds.csv'
  ro <- 'resultados/preprocesamiento_baseline/07_baseline_oof.csv'
  verificar(all(file.exists(c(rp,rb,ro,'codigo/05_preprocesamiento_baseline.R'))),'Faltan archivos de etapa 05.')
  e <- new.env(parent=globalenv()); anterior <- options(hotel.ejecutar_05=FALSE)
  on.exit(options(anterior),add=TRUE)
  source('codigo/05_preprocesamiento_baseline.R',local=e,encoding='UTF-8')
  obj <- readRDS(rp); base <- utils::read.csv(rb,stringsAsFactors=FALSE)
  base_oof <- utils::read.csv(ro,stringsAsFactors=FALSE)
  folds <- obj$folds; final <- obj$ajuste_final
  verificar(identical(names(folds),paste0('Fold_',1:4))&&identical(as.character(base$fold),names(folds)), 'Folds distintos de baseline.')
  verificar(nrow(base_oof)==26066L&&sum(base_oof$y)==736L&&!anyDuplicated(base_oof$id_fila),'OOF de baseline invalido.')
  verificar(nrow(final$escalada)==38250L&&sum(final$y)==974L&&!anyDuplicated(final$id),'Ajuste final invalido.')
  set.seed(obj$semilla)
  # Grilla original mas 101 y 201 para estudiar mayor suavidad en clase rara.
  ks <- c(3L,5L,7L,9L,11L,15L,21L,31L,41L,51L,101L,201L)
  fuerza <- 10 # pseudo-observaciones con prevalencia del entrenamiento, fijada a priori.
  variantes <- c('cruda','suavizada')
  id_config <- function(k,v) sprintf('KNN_%03d_%s',k,v)
  # Prueba local determinista: cuatro puntos empatados en distancia, k=1.
  xx <- matrix(c(-1,1,-1,1),ncol=1,dimnames=list(NULL,'x'))
  qq <- matrix(0,ncol=1,dimnames=list(NULL,'x'))
  prueba <- hotel_prob_knn(xx,c(0,0,1,1),qq,c(1L,2L),fuerza)
  verificar(all(prueba$n_efectivo==4)&&all(prueba$cruda==0.5)&&all(prueba$suavizada==0.5),'Fallo en prueba de empates KNN.')
  # Verificar que la media del voto y el suavizado tengan la formula correcta.
  xx2 <- matrix(c(0,1,3,7),ncol=1,dimnames=list(NULL,'x'))
  prueba2 <- hotel_prob_knn(xx2,c(1,0,0,0),qq,c(1L,2L),fuerza)
  verificar(isTRUE(all.equal(as.numeric(prueba2$cruda),c(1,0.5)))&&
    isTRUE(all.equal(as.numeric(prueba2$suavizada),c((1+2.5)/11,(1+2.5)/12))), 'Fallo en prueba de suavizado KNN.')
  tabla <- list(); pred <- list(); diag <- list(); z <- 0L
  validar <- function(d) verificar(is.matrix(d$escalada)&&all(is.finite(d$escalada))&&
    nrow(d$escalada)==length(d$y)&&length(d$id)==length(d$y)&&all(d$y %in% c(0,1))&&
    all(c(0,1)%in%d$y)&&!anyDuplicated(d$id),'Matriz o etiquetas invalidas.')
  for (i in seq_along(folds)) {
    f <- folds[[i]]; tr <- f$entrenamiento; va <- f$validacion; nombre <- names(folds)[i]
    validar(tr); validar(va)
    verificar(identical(colnames(tr$escalada),colnames(va$escalada))&&!length(intersect(tr$id,va$id)), 'Solapamiento o columnas incompatibles.')
    bo <- base_oof[base_oof$fold==nombre,,drop=FALSE]
    verificar(identical(as.character(bo$id_fila),as.character(va$id))&&identical(as.numeric(bo$y),as.numeric(va$y)),'Validacion distinta de baseline.')
    cat('Calculando vecinos KNN en',nombre,'...\n'); flush.console()
    inicio <- proc.time()[['elapsed']]
    res <- hotel_prob_knn(tr$escalada,tr$y,va$escalada,ks,fuerza)
    tiempo <- proc.time()[['elapsed']]-inicio
    diag[[i]] <- data.frame(fold=nombre,k=ks,n_validacion=length(va$y),
      n_empates=colSums(sweep(res$n_efectivo,2L,ks,FUN='-')>0),
      vecinos_efectivos_media=colMeans(res$n_efectivo),vecinos_efectivos_max=apply(res$n_efectivo,2L,max),
      filas_busqueda_ampliada=res$n_ampliadas,segundos_busqueda_fold=tiempo)
    for (j in seq_along(ks)) for(v in variantes) {
      p <- res[[v]][,j]; mt <- e$hotel_metricas(va$y,p); z <- z+1L
      id <- id_config(ks[j],v)
      tabla[[z]] <- data.frame(configuracion=id,modelo='KNN',k=ks[j],variante=v,fold=nombre,mt,
        delta_log_loss=mt$log_loss-base$log_loss[i],delta_pr_auc=mt$pr_auc-base$pr_auc[i])
      pred[[z]] <- data.frame(configuracion=id,modelo='KNN',k=ks[j],variante=v,fold=nombre,
        id_fila=va$id,y=va$y,probabilidad=p,clase=as.integer(p>=0.5))
    }
    cat('[OK]',nombre,'| validacion:',length(va$y),'| segundos:',round(tiempo,1),'\n'); flush.console()
  }
  tabla <- do.call(rbind,tabla); pred <- do.call(rbind,pred); diag <- do.call(rbind,diag)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(unique(tabla$configuracion),function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]
    verificar(nrow(a)==4L,'Configuracion con folds incompletos.')
    rr <- a[1,c('configuracion','modelo','k','variante'),drop=FALSE]
    for(v in cols) {
      x <- a[[v]]; x <- x[is.finite(x)]; n <- length(x)
      rr[[paste0(v,'_media')]] <- if(n)mean(x)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1)stats::sd(x)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }
    rr
  }))
  # Mismo criterio probabilistico que logistica; en empate exacto, mayor k
  # y luego cruda (menos parametros). No se usa umbral ni test para elegir.
  resumen <- resumen[order(resumen$log_loss_media,-resumen$k,resumen$variante!='cruda'),,drop=FALSE]
  verificar(nrow(resumen)==24L&&all(is.finite(resumen$log_loss_media)),'Grilla KNN incompleta.')
  resumen$seleccionado <- seq_len(nrow(resumen))==1L; elegido <- resumen[1,,drop=FALSE]
  oof <- pred[pred$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(oof)==26066L&&sum(oof$y)==736L&&!anyDuplicated(oof$id_fila),'OOF seleccionado incompleto.')
  validar(final)
  # KNN no estima coeficientes: el ajuste final conserva matriz y etiquetas.
  carpeta <- 'resultados/knn'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(diag,'03_diagnostico_vecinos.csv'); exportar(oof,'04_knn_oof.csv')
  exportar(elegido,'05_configuracion_seleccionada.csv'); exportar(pred,'06_oof_todas_configuraciones.csv')
  saveRDS(list(motor='FNN_kd_tree',configuracion=elegido$configuracion,k=elegido$k,
    variante=elegido$variante,fuerza=fuerza,pre=final$pre,columnas=colnames(final$escalada),
    x=final$escalada,y=final$y,prevalencia=mean(final$y),n_ajuste=length(final$y),
    md5_preprocesamiento=unname(tools::md5sum(rp)),md5_csv=obj$md5_csv,semilla=obj$semilla),file.path(carpeta,'modelo_knn.rds'))
  writeLines(c('ETAPA 07 - KNN',
    'Solo matrices escaladas de etapa 05; mismos cuatro folds, sin reequilibrio ni escala adicional.',
    'Distancia euclidea, voto uniforme, busqueda exacta FNN. Se incluyen todos los empates en la frontera k.',
    'Tolerancia de distancia: 1e-10 * max(1, distancia de corte). Se amplia busqueda cuando faltan empatados.',
    'Grilla original de Grupo 8 mas 101 y 201. Dos variantes: voto crudo y suavizado hacia prevalencia de entrenamiento.',
    'Suavizado: (positivos vecinos + 10 * prevalencia entrenamiento)/(vecinos efectivos + 10). No es calibracion final.',
    'Seleccion: minimo log-loss medio; empate exacto, mayor k y luego voto crudo. SD descriptiva entre folds.',
    'PR-AUC = average precision con empates agrupados. Umbral 0.5 provisional; costo NA.',
    'El modelo KNN conserva matriz y etiquetas de ajuste final; no se predice calibracion, politica ni test.',
    paste('Seleccion:',elegido$configuracion),paste('FNN:',as.character(utils::packageVersion('FNN'))),
    paste('MD5 preprocesamiento:',unname(tools::md5sum(rp))), '',capture.output(utils::sessionInfo())),file.path(carpeta,'07_registro_knn.txt'))
  cat('\n[OK] 4 folds comunes | 24 configuraciones | 96 evaluaciones.\n')
  print(utils::head(resumen[,c('configuracion','k','variante','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],6L),row.names=FALSE,digits=6)
  cat('Baseline: ROC-AUC',round(mean(base$roc_auc),6),'| PR-AUC',round(mean(base$pr_auc),6),'| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion KNN:',elegido$configuracion,'| k:',elegido$k,'| variante:',elegido$variante,'\n')
  cat('[OK] OOF seleccionadas:',nrow(oof),'| Positivos:',sum(oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Archivos en',carpeta,'\n')
  cat('KNN COMPLETADO. Calibracion, politica y test sin evaluar.\n')
  invisible(resumen)
}

if(isTRUE(getOption('hotel.ejecutar_07',TRUE))) hotel_ejecutar_07()
