# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 06: regresion logistica clasica y Ridge (glmnet).
# Referencia: Grupo 8, Trabajo R Est.R, secciones 12.3 y 12.4.
# Ajuste y seleccion solo con matrices de etapa 05 y sus cuatro folds.
# No se consulta calibracion, politica ni test. No se modifica el desbalance.
# Umbral 0.5 provisional; costos pendientes. PR-AUC = average precision.
# Dependencia: instalar glmnet una sola vez si no esta disponible.
# Revision 06.1: compatibilidad de controles con glmnet 5.x y versiones anteriores.

hotel_ejecutar_06 <- function() {
  verificar <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'), 'Abre primero el proyecto .Rproj.')
  verificar(requireNamespace('glmnet', quietly=TRUE),
    'Falta glmnet. Ejecuta install.packages("glmnet") en la consola y vuelve a ejecutar 06.')
  ruta_pre <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  ruta_bas <- 'resultados/preprocesamiento_baseline/05_baseline_folds.csv'
  ruta_oof <- 'resultados/preprocesamiento_baseline/07_baseline_oof.csv'
  verificar(all(file.exists(c(ruta_pre,ruta_bas,ruta_oof,'codigo/05_preprocesamiento_baseline.R'))),
    'Faltan archivos de la etapa 05. Ejecutala primero.')
  e <- new.env(parent=globalenv())
  anterior <- options(hotel.ejecutar_05=FALSE)
  on.exit(options(anterior),add=TRUE)
  source('codigo/05_preprocesamiento_baseline.R',local=e,encoding='UTF-8')
  obj <- readRDS(ruta_pre)
  base <- utils::read.csv(ruta_bas,stringsAsFactors=FALSE)
  base_oof <- utils::read.csv(ruta_oof,stringsAsFactors=FALSE)
  folds <- obj$folds; final <- obj$ajuste_final
  verificar(identical(names(folds),paste0('Fold_',1:4))&&
    identical(as.character(base$fold),names(folds)), 'Folds distintos de baseline.')
  verificar(nrow(base_oof)==26066L && sum(base_oof$y)==736L &&
    !anyDuplicated(base_oof$id_fila), 'Predicciones del baseline incompatibles.')
  verificar(nrow(final$escalada)==38250L && sum(final$y)==974L &&
    !anyDuplicated(final$id), 'Ajuste final incompatible.')
  set.seed(obj$semilla)
  # Grilla fijada antes de evaluar. Misma escala de etapa 05; no reescalar en glmnet.
  lambdas <- 10^seq(1,-4,length.out=15L)
  ids_ridge <- sprintf('Ridge_%02d',seq_along(lambdas))
  capturar <- function(expr) {
    adv <- character(); inicio <- proc.time()[['elapsed']]
    valor <- tryCatch(withCallingHandlers(force(expr),warning=function(w) {
      adv <<- c(adv,conditionMessage(w)); invokeRestart('muffleWarning')
    }),error=function(err) err)
    list(valor=valor,advertencias=unique(adv),segundos=proc.time()[['elapsed']]-inicio)
  }
  validar_xy <- function(d) {
    verificar(is.matrix(d$escalada)&&all(is.finite(d$escalada))&&
      nrow(d$escalada)==length(d$y)&&length(d$id)==length(d$y)&&
      all(d$y %in% c(0,1))&&all(c(0,1)%in%d$y)&&!anyDuplicated(d$id)&&
      !anyDuplicated(colnames(d$escalada)), 'Matriz, etiquetas o IDs invalidos.')
  }
  ajustar_clasica <- function(x,y) {
    diseno <- cbind('(Intercept)'=1,x)
    cap <- capturar(stats::glm.fit(x=diseno,y=y,family=stats::binomial(),
      control=stats::glm.control(maxit=200,epsilon=1e-8)))
    verificar(!inherits(cap$valor,'error'),paste('GLM fallo:',if(inherits(cap$valor,'error'))conditionMessage(cap$valor) else ''))
    m <- cap$valor; beta <- m$coefficients; alias <- is.na(beta)
    # Coeficientes no identificables se representan como cero solo para predecir.
    # No se presentan como estimaciones identificadas ni se permite elegir este GLM.
    bpred <- beta; bpred[alias] <- 0
    verificar(all(is.finite(bpred)),'Coeficientes GLM no finitos.')
    maxbeta <- max(abs(bpred))
    # Umbral 20: alerta numerica conservadora, no prueba formal de separacion.
    estable <- isTRUE(m$converged)&&!isTRUE(m$boundary)&&!any(alias)&&
      !length(cap$advertencias)&&maxbeta<=20
    list(beta=beta,beta_pred=bpred,estable=estable,convergio=isTRUE(m$converged),
      frontera=isTRUE(m$boundary),alias=sum(alias),rango=m$rank,iter=m$iter,
      max_abs_beta=maxbeta,advertencias=cap$advertencias,segundos=cap$segundos)
  }
  predecir_clasica <- function(m,x) {
    verificar(identical(names(m$beta_pred),c('(Intercept)',colnames(x))), 'Columnas GLM desalineadas.')
    as.numeric(stats::plogis(cbind(1,x)%*%m$beta_pred))
  }
  ajustar_ridge <- function(x,y,lam) {
    # glmnet >= 5.0 recibe los controles por llamada en una lista.
    # En versiones anteriores se mantienen los argumentos originales.
    args <- list(x=x,y=y,family='binomial',alpha=0,lambda=lam,
      standardize=FALSE,intercept=TRUE)
    if ('control' %in% names(formals(glmnet::glmnet))) {
      args$control <- list(thresh=1e-8,maxit=1000000L)
    } else {
      args$thresh <- 1e-8
      args$maxit <- 1000000L
    }
    cap <- capturar(do.call(glmnet::glmnet,args))
    verificar(!inherits(cap$valor,'error'),paste('Ridge fallo:',if(inherits(cap$valor,'error'))conditionMessage(cap$valor) else ''))
    m <- cap$valor
    verificar(isTRUE(m$jerr==0)&&!length(cap$advertencias)&&length(m$lambda)==length(lam)&&
      all(abs(log(m$lambda)-log(lam))<1e-10),
      paste('Ridge no completo la grilla:',paste(cap$advertencias,collapse=' | ')))
    cap
  }
  metricas <- list(); preds <- list(); diag <- list(); z <- 0L
  agregar <- function(id,modelo,lambda,k,p,estable) {
    f <- folds[[k]]; y <- f$validacion$y; fold <- names(folds)[k]
    z <<- z+1L
    mt <- e$hotel_metricas(y,p)
    metricas[[z]] <<- data.frame(configuracion=id,modelo=modelo,lambda=lambda,fold=fold,
      estable=estable,mt,delta_log_loss=mt$log_loss-base$log_loss[k],
      delta_pr_auc=mt$pr_auc-base$pr_auc[k],stringsAsFactors=FALSE)
    preds[[z]] <<- data.frame(configuracion=id,modelo=modelo,lambda=lambda,fold=fold,
      id_fila=f$validacion$id,y=y,probabilidad=p,clase=as.integer(p>=0.5),stringsAsFactors=FALSE)
  }
  for(k in seq_along(folds)) {
    f <- folds[[k]]; tr <- f$entrenamiento; va <- f$validacion
    validar_xy(tr); validar_xy(va)
    verificar(identical(colnames(tr$escalada),colnames(va$escalada))&&
      !length(intersect(tr$id,va$id)), 'Solapamiento o columnas incompatibles.')
    b <- base_oof[base_oof$fold==names(folds)[k],,drop=FALSE]
    verificar(identical(as.character(b$id_fila),as.character(va$id))&&
      identical(as.numeric(b$y),as.numeric(va$y)), 'Validacion diferente del baseline.')
    cat('Entrenando logistica clasica y Ridge en',names(folds)[k],'...\n')
    g <- ajustar_clasica(tr$escalada,tr$y)
    agregar('Clasica','Logistica clasica',NA_real_,k,predecir_clasica(g,va$escalada),g$estable)
    diag[[k]] <- data.frame(fold=names(folds)[k],convergio=g$convergio,estable=g$estable,
      frontera=g$frontera,alias=g$alias,rango=g$rango,iteraciones=g$iter,
      max_abs_beta=g$max_abs_beta,advertencias=paste(g$advertencias,collapse=' | '),
      segundos_clasica=g$segundos,stringsAsFactors=FALSE)
    r <- ajustar_ridge(tr$escalada,tr$y,lambdas)
    pr <- as.matrix(stats::predict(r$valor,newx=va$escalada,s=lambdas,type='response'))
    verificar(nrow(pr)==length(va$y)&&ncol(pr)==length(lambdas),'Prediccion Ridge incompleta.')
    for(j in seq_along(lambdas)) agregar(ids_ridge[j],'Logistica Ridge',lambdas[j],k,pr[,j],TRUE)
    diag[[k]]$segundos_ridge <- r$segundos
  }
  tabla <- do.call(rbind,metricas); oof <- do.call(rbind,preds); diagnosticos <- do.call(rbind,diag)
  ids <- c('Clasica',ids_ridge)
  cols <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','accuracy','costo','delta_log_loss','delta_pr_auc')
  resumen <- do.call(rbind,lapply(ids,function(id) {
    a <- tabla[tabla$configuracion==id,,drop=FALSE]
    verificar(nrow(a)==4L,'Configuracion con folds incompletos.')
    rr <- data.frame(configuracion=id,modelo=a$modelo[1],lambda=a$lambda[1],
      estable_todos=all(a$estable),stringsAsFactors=FALSE)
    for(v in cols) {
      x <- a[[v]]; x <- x[is.finite(x)]; n <- length(x)
      rr[[paste0(v,'_media')]] <- if(n)mean(x)else NA_real_
      rr[[paste0(v,'_sd')]] <- if(n>1)stats::sd(x)else NA_real_
      rr[[paste0(v,'_folds_definidos')]] <- n
    }
    rr
  }))
  # Seleccion dentro de la familia logistica: minimo log-loss promedio entre
  # candidatos numericamente estables. En empate exacto preferir clasica,
  # o mayor lambda Ridge. No se usa el umbral 0.5 para seleccionar.
  candidatos <- resumen[resumen$estable_todos & is.finite(resumen$log_loss_media),,drop=FALSE]
  verificar(nrow(candidatos)>0L,'No hay candidatos logisticos estables.')
  orden <- order(candidatos$log_loss_media,candidatos$configuracion!='Clasica',
    -ifelse(is.na(candidatos$lambda),0,candidatos$lambda))
  elegido <- candidatos[orden[1],,drop=FALSE]
  resumen$seleccionado <- resumen$configuracion==elegido$configuracion
  seleccionado_oof <- oof[oof$configuracion==elegido$configuracion,,drop=FALSE]
  verificar(nrow(seleccionado_oof)==26066L&&sum(seleccionado_oof$y)==736L&&
    !anyDuplicated(seleccionado_oof$id_fila),'OOF seleccionado incompleto.')
  # Ajustar solo con bloque final de ajuste. No calibrar ni elegir politica aqui.
  validar_xy(final)
  if(elegido$configuracion=='Clasica') {
    ajuste <- ajustar_clasica(final$escalada,final$y)
    verificar(ajuste$estable,'GLM seleccionado inestable en ajuste final. Revisar antes de continuar.')
    beta <- ajuste$beta
    motor <- 'glm_clasico'
  } else {
    # Reajustar la misma ruta para reproducir el procedimiento de validacion.
    ajuste <- ajustar_ridge(final$escalada,final$y,lambdas)$valor
    beta <- as.matrix(stats::coef(ajuste,s=elegido$lambda))[,1]
    motor <- 'glmnet_ridge'
  }
  verificar(all(is.finite(beta))&&identical(names(beta),c('(Intercept)',colnames(final$escalada))),
    'Coeficientes finales invalidos.')
  # Tabla descriptiva: OR por unidad de matriz (1 DE de numericas, dummy 0->1).
  # No se interpretan como efectos causales; Ridge es penalizado.
  coeficientes <- data.frame(termino=names(beta),coeficiente=as.numeric(beta),
    odds_ratio=exp(as.numeric(beta)),stringsAsFactors=FALSE)
  carpeta <- 'resultados/logistica'; dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_folds.csv'); exportar(resumen,'02_comparacion_configuraciones.csv')
  exportar(diagnosticos,'03_diagnostico_clasica.csv'); exportar(seleccionado_oof,'04_logistica_oof.csv')
  exportar(elegido,'05_configuracion_seleccionada.csv'); exportar(coeficientes,'06_coeficientes_finales.csv')
  exportar(oof,'07_oof_todas_configuraciones.csv')
  saveRDS(list(modelo=ajuste,motor=motor,lambda=elegido$lambda,configuracion=elegido$configuracion,
    pre=final$pre,columnas=colnames(final$escalada),coeficientes=beta,
    md5_preprocesamiento=unname(tools::md5sum(ruta_pre)),md5_csv=obj$md5_csv,
    semilla=obj$semilla,n_ajuste=length(final$y)),file.path(carpeta,'modelo_logistica.rds'))
  writeLines(c('ETAPA 06 - REGRESION LOGISTICA',
    'Clasica (glm.fit binomial logit) y Ridge (glmnet alpha=0). Grilla de 15 lambdas.',
    'Solo matrices de ajuste de etapa 05. Sin reequilibrio. Sin lectura de calibracion, politica o test.',
    'Mismos folds e IDs que baseline. Dummies sin escala adicional. Intercepto no penalizado.',
    'Alerta GLM: no convergencia, frontera, alias, advertencias o max abs beta > 20; no es prueba formal de separacion.',
    'GLM con alerta se reporta, pero no puede seleccionarse; revisar diagnosticos.',
    'Seleccion por log-loss media de cuatro folds entre candidatos estables; empates: clasica, luego mayor lambda.',
    'PR-AUC = average precision agrupando empates. Umbral 0.5 provisional. Costo sin definir (NA).',
    'SD entre folds descriptiva; resultados de seleccion no son evaluacion independiente.',
    'Modelo de familia reajustado solo en ajuste final; aun no es sistema final del proyecto.',
    'Odds ratios descriptivos y condicionales, no causales; numericas por DE de ajuste, dummy vs referencia.',
    paste('Seleccion:',elegido$configuracion,'lambda:',elegido$lambda),
    paste('glmnet:',as.character(utils::packageVersion('glmnet'))),
    'Revision 06.1: controles thresh y maxit compatibles con la API instalada; valores sin cambios.',
    paste('MD5 preprocesamiento:',unname(tools::md5sum(ruta_pre))),
    '',capture.output(utils::sessionInfo())),file.path(carpeta,'08_registro_logistica.txt'))
  cat('\n[OK] 4 folds comunes | 16 configuraciones | 64 evaluaciones.\n')
  print(diagnosticos[,c('fold','convergio','estable','alias','max_abs_beta')],row.names=FALSE)
  cat('\nComparacion logistica clasica y candidato seleccionado:\n')
  print(resumen[resumen$configuracion=='Clasica'|resumen$seleccionado,
    c('configuracion','lambda','estable_todos','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=6)
  cat('Baseline: ROC-AUC',round(mean(base$roc_auc),6),'| PR-AUC',round(mean(base$pr_auc),6),
    '| Log-loss',round(mean(base$log_loss),6),'\n')
  cat('[OK] Seleccion logistica:',elegido$configuracion,'| Lambda:',elegido$lambda,'\n')
  cat('[OK] OOF seleccionadas:',nrow(seleccionado_oof),'| Positivos:',sum(seleccionado_oof$y),'\n')
  cat('[OK] Ajuste final:',length(final$y),'| Archivos en',carpeta,'\n')
  cat('LOGISTICA COMPLETADA. Calibracion, politica y test sin evaluar.\n')
  invisible(resumen)
}

if(isTRUE(getOption('hotel.ejecutar_06',TRUE))) hotel_ejecutar_06()
