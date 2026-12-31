# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 15: sensibilidad al desbalance, validacion independiente de calibradores,
# seleccion por costo y capacidad diaria, y congelacion del sistema.
# Antecedente: Grupo 8, etapa 19: Youden 0.25 y sensibilidad de costos.
# No se abre el test ni se lee el CSV original. No se reajustan los 8 candidatos.
# Los costos y cupos son escenarios ilustrativos, no estimaciones de los hoteles.

hotel_control_15 <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call.=FALSE)

# Desempate reproducible, independiente de la respuesta y del orden de filas.
# Se usa el identificador tecnico SOLO para resolver empates, no para predecir.
hotel_rango_diario_15 <- function(p, fecha, id, semilla=2026L) {
  hotel_control_15(length(p)>0L && length(p)==length(fecha) && length(p)==length(id) &&
    all(is.finite(p)) && all(p>=0 & p<=1) && !anyNA(fecha) && !anyNA(id) &&
    !anyDuplicated(id) && all(is.finite(as.numeric(id))), 'Entradas de ranking invalidas.')
  llave <- (as.numeric(id)*1103515245 + as.numeric(semilla)*48271) %% 2147483647
  grupos <- split(seq_along(p),as.character(fecha))
  rango <- tam <- integer(length(p))
  for(ix in grupos) {
    orden <- ix[order(-p[ix],llave[ix],id[ix])]
    rango[orden] <- seq_along(orden)
    tam[ix] <- length(ix)
  }
  list(rango=rango,n_dia=tam)
}

# Reutilizar en etapa 16 sin aprender umbrales del test.
# umbral=0: top-k diario; Inf: no intervenir. Cualquier otro valor: umbral + cupo.
hotel_clase_politica_15 <- function(p,fecha,id,umbral,capacidad,semilla=2026L) {
  hotel_control_15(length(umbral)==1L && !is.na(umbral) && umbral>=0 &&
    (umbral<=1 || is.infinite(umbral)) && length(capacidad)==1L &&
    is.finite(capacidad) && capacidad>=0 && capacidad<=1,'Politica invalida.')
  r <- hotel_rango_diario_15(p,fecha,id,semilla)
  as.integer(p>=umbral & r$rango<=floor(capacidad*r$n_dia+1e-10))
}

# Prueba adicional de desbalance: pesos positivos 5 y 10 y grilla de etapa 06.
# Los pesos intervienen SOLO en entrenamiento, nunca en validacion ni calibracion.
# Restamos log(peso positivo) del logit para compensar el cambio de odds
# inducido por los pesos. La correccion no garantiza calibracion bajo regularizacion.
hotel_ridge_ponderado_15 <- function(pre,e,ruta_pre) {
  v <- hotel_control_15
  lambdas <- 10^seq(1,-4,length.out=15L); pesos <- c(5,10)
  ajustar <- function(d,w) {
    args <- list(x=d$escalada,y=d$y,family='binomial',alpha=0,lambda=lambdas,
      standardize=FALSE,intercept=TRUE,weights=ifelse(d$y==1,w,1))
    if('control'%in%names(formals(glmnet::glmnet))) args$control <- list(thresh=1e-8,maxit=1000000L) else {
      args$thresh <- 1e-8; args$maxit <- 1000000L
    }
    m <- do.call(glmnet::glmnet,args)
    v(isTRUE(m$jerr==0)&&length(m$lambda)==length(lambdas)&&
      all(abs(log(m$lambda)-log(lambdas))<1e-10),'Ridge ponderado no completo la grilla.')
    m
  }
  set.seed(pre$semilla)
  filas <- list(); preds <- list(); z <- 0L
  for(k in seq_along(pre$folds)) {
    f <- pre$folds[[k]]; tr <- f$entrenamiento; va <- f$validacion
    v(!length(intersect(tr$id,va$id))&&identical(colnames(tr$escalada),colnames(va$escalada)),
      'Fold ponderado incompatible.')
    cat('Sensibilidad desbalance: Ridge ponderado en',names(pre$folds)[k],'...\n'); flush.console()
    for(w in pesos) {
      m <- ajustar(tr,w)
      eta <- as.matrix(stats::predict(m,newx=va$escalada,s=lambdas,type='link'))
      v(nrow(eta)==length(va$y)&&ncol(eta)==length(lambdas)&&all(is.finite(eta)),'Scores ponderados invalidos.')
      for(j in seq_along(lambdas)) {
        z <- z+1L; p <- stats::plogis(eta[,j]-log(w)); cfg <- sprintf('RidgeP_w%d_L%02d',w,j)
        filas[[z]] <- data.frame(configuracion=cfg,peso_positivo=w,lambda=lambdas[j],fold=names(pre$folds)[k],e$hotel_metricas(va$y,p))
        preds[[z]] <- data.frame(configuracion=cfg,fold=names(pre$folds)[k],id_fila=va$id,y=va$y,probabilidad=p)
      }
    }
  }
  tab <- do.call(rbind,filas); oof <- do.call(rbind,preds)
  v(nrow(tab)==120L,'Evaluaciones ponderadas incompletas.')
  resumen <- do.call(rbind,lapply(split(tab,tab$configuracion),function(d) {
    v(nrow(d)==4L,'Falta fold ponderado.')
    data.frame(configuracion=d$configuracion[1],peso_positivo=d$peso_positivo[1],lambda=d$lambda[1],
      log_loss_media=mean(d$log_loss),log_loss_sd=stats::sd(d$log_loss),roc_auc_media=mean(d$roc_auc),
      pr_auc_media=mean(d$pr_auc),brier_media=mean(d$brier))
  }))
  resumen <- resumen[order(resumen$log_loss_media,resumen$peso_positivo,-resumen$lambda),,drop=FALSE]
  elegido <- resumen[1L,,drop=FALSE]; oo <- oof[oof$configuracion==elegido$configuracion,,drop=FALSE]
  v(nrow(oo)==26066L&&sum(oo$y)==736L&&!anyDuplicated(oo$id_fila),'OOF ponderadas incompatibles.')
  final <- pre$ajuste_final; fit <- ajustar(final,elegido$peso_positivo)
  beta <- as.matrix(stats::coef(fit,s=elegido$lambda))[,1L]
  v(identical(names(beta),c('(Intercept)',colnames(final$escalada)))&&all(is.finite(beta)),'Coeficientes ponderados invalidos.')
  beta[1L] <- beta[1L]-log(elegido$peso_positivo)
  mod <- list(motor='glmnet_ridge',configuracion=elegido$configuracion,lambda=elegido$lambda,
    peso_positivo=elegido$peso_positivo,pre=final$pre,columnas=colnames(final$escalada),coeficientes=beta,
    md5_preprocesamiento=unname(tools::md5sum(ruta_pre)),md5_csv=pre$md5_csv,semilla=pre$semilla,n_ajuste=length(final$y))
  list(modelo=mod,metricas=tab,resumen=resumen,seleccion=elegido,oof=oo)
}

hotel_ejecutar_15 <- function() {
  v <- hotel_control_15
  v(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre el proyecto .Rproj.')
  rc <- 'resultados/calibracion/calibradores.rds'
  rd <- 'resultados/particion/desarrollo.rds'
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  r14 <- 'codigo/14_calibracion.R'
  rb <- 'resultados/preprocesamiento_baseline/07_baseline_oof.csv'
  v(all(file.exists(c(rc,rd,rp,r14,rb))),'Faltan archivos de etapas 03, 05 o 14.')
  # Cargar funciones sin volver a ejecutar la calibracion ni los modelos.
  h <- new.env(parent=globalenv()); op <- options(hotel.ejecutar_14=FALSE)
  on.exit(options(op),add=TRUE); source(r14,local=h,encoding='UTF-8')
  e <- h$hotel_cargar_funciones_14()
  cal <- readRDS(rc); dev <- readRDS(rd); pre <- readRDS(rp)
  v(length(cal$modelos)==8L&&identical(cal$tipos,c('original','intercepto','sigmoide'))&&
    identical(dev$md5_csv,cal$md5_csv)&&identical(pre$md5_csv,cal$md5_csv)&&
    identical(dev$fechas,cal$fechas)&&identical(pre$md5_particion,unname(tools::md5sum(rd))), 'Fuentes de desarrollo incompatibles.')
  v(all(file.exists(names(cal$huellas)))&&identical(unname(tools::md5sum(names(cal$huellas))),unname(cal$huellas)),
    'Un modelo o fuente cambio despues de calibrar; revisar antes de seguir.')
  v(length(cal$calibradores)==8L&&identical(names(cal$calibradores),cal$modelos),'Calibradores incompatibles.')
  # Declarar los escenarios antes de consultar las etiquetas del bloque politica.
  ratios <- c(1,5,10,20); capacidades <- c(.05,.10,.20)
  ratio_principal <- 10; capacidad_principal <- .10
  umbrales <- sort(unique(c(0,.005,.01,.015,.02,.025,.03,.04,.05,.075,.10,.15,.20,.30,.50,1,1/(1+ratios),Inf)))
  semilla <- pre$semilla
  v(length(semilla)==1L&&is.finite(semilla),'Semilla invalida.')
  # Pruebas de cupo, desempate y no-intervencion.
  p0 <- rep(.2,20); dia0 <- rep(as.Date(c('2017-01-01','2017-01-02')),each=10); id0 <- 1:20
  a0 <- hotel_clase_politica_15(p0,dia0,id0,0,.1,semilla)
  b0 <- hotel_clase_politica_15(rev(p0),rev(dia0),rev(id0),0,.1,semilla)
  v(identical(a0,rev(b0))&&all(tapply(a0,dia0,sum)==1L)&&
    sum(hotel_clase_politica_15(p0,dia0,id0,Inf,.1,semilla))==0L,'Fallo prueba sintetica de politica.')
  # Sensibilidad adicional de desbalance. Se decide por CV exclusivamente.
  # Se incorpora despues de ver etapas previas, pero antes de evaluar politica.
  pond <- hotel_ridge_ponderado_15(pre,e,rp)
  base_oof <- utils::read.csv(rb,stringsAsFactors=FALSE)
  j0 <- match(pond$oof$id_fila,base_oof$id_fila)
  v(!anyNA(j0)&&all(pond$oof$y==base_oof$y[j0])&&all(pond$oof$fold==base_oof$fold[j0]),'OOF ponderadas distintas del baseline.')
  cat('[OK] Ridge ponderado: 30 configuraciones | 120 evaluaciones. Seleccion:',pond$seleccion$configuracion,'\n')
  # Calibrar solo el candidato adicional en el bloque ya reservado para ello.
  ci <- dev$bloques$calibracion; ai <- dev$bloques$ajuste; i <- dev$bloques$politica
  meta_all <- dev$datos$metadatos
  v(length(ci)==6186L&&length(ai)==38250L&&length(i)==4717L&&!anyDuplicated(c(ai,ci,i))&&
    all(meta_all$fecha_maduracion[ai]<dev$fechas$inicio_calibracion)&&
    all(meta_all$fecha_maduracion[ci]<dev$fechas$inicio_politica)&&
    all(meta_all$fecha_maduracion[i]<dev$fechas$inicio_test)&&
    all(meta_all$fecha_corte[i]>=dev$fechas$inicio_politica&meta_all$fecha_corte[i]<dev$fechas$fin_politica),
    'Bloques o maduracion incompatibles.')
  pc <- h$hotel_predecir_base_14(pond$modelo,dev$datos$predictores[ci,,drop=FALSE],e)
  yc <- dev$datos$respuesta[ci]
  v(sum(yc)==127L,'Bloque de calibracion distinto de etapa 14.')
  tipos <- cal$tipos; nuevo <- 'Logistica Ridge ponderada'
  cpond <- setNames(lapply(tipos,function(t)h$hotel_calibrador_14(pc,yc,t)),tipos)
  diagpond <- do.call(rbind,lapply(tipos,function(t) {
    q <- h$hotel_aplicar_calibrador_14(cpond[[t]],pc)
    data.frame(modelo=nuevo,variante=t,evaluacion='diagnostico_calibracion',e$hotel_metricas(yc,q),
      prob_media=mean(q),intercepto=cpond[[t]]$a,pendiente=cpond[[t]]$b)
  }))
  # Solo ahora se consulta politica. No se utilizan datos de test.
  meta <- meta_all[i,,drop=FALSE]; x <- dev$datos$predictores[i,,drop=FALSE]; y <- dev$datos$respuesta[i]
  fecha <- meta$fecha_corte; id <- meta$id_fila
  v(length(y)==4717L&&all(y%in%c(0,1))&&length(unique(y))==2L&&!anyDuplicated(id),'Bloque politica invalido.')
  cat('[OK] Bloque de politica:',length(y),'| Positivos:',sum(y),'| Dias:',length(unique(fecha)),'\n'); flush.console()
  modelos <- c(cal$modelos,nuevo); calibradores <- c(cal$calibradores,setNames(list(cpond),nuevo))
  probabilidades <- list(); metricas <- list(); pred <- list(); bins <- list(); z <- 0L
  for(nombre in modelos) {
    cat('Validando politica:',nombre,'...\n'); flush.console()
    m <- if(nombre=='Baseline') cal$baseline else if(nombre==nuevo) pond$modelo else readRDS(cal$rutas_modelos[[nombre]])
    p <- h$hotel_predecir_base_14(m,x,e)
    for(t in tipos) {
      z <- z+1L; q <- h$hotel_aplicar_calibrador_14(calibradores[[nombre]][[t]],p)
      probabilidades[[z]] <- q; b <- h$hotel_bins_14(y,q)
      metricas[[z]] <- data.frame(candidato=z,modelo=nombre,variante=t,e$hotel_metricas(y,q),prob_media=mean(q),
        ece=sum(b$n*abs(b$prob_media-b$frecuencia))/length(y))
      pred[[z]] <- data.frame(candidato=z,modelo=nombre,variante=t,id_fila=id,fecha_corte=fecha,y=y,probabilidad=q)
      bins[[z]] <- data.frame(candidato=z,modelo=nombre,variante=t,b)
    }
    rm(m); invisible(gc(verbose=FALSE))
  }
  met <- do.call(rbind,metricas); pr <- do.call(rbind,pred); bn <- do.call(rbind,bins)
  v(nrow(met)==27L&&nrow(pr)==27L*4717L,'Predicciones de politica incompletas.')
  # Cada politica ordena por riesgo y aplica un cupo por fecha de corte,
  # compartido entre hoteles: floor(capacidad * reservas elegibles del dia).
  # Los cupos no usados no se trasladan a otro dia. Se permite no actuar.
  filas <- list(); k <- 0L; div <- function(a,b) if(b>0) a/b else NA_real_
  for(j in seq_len(nrow(met))) {
    p <- probabilidades[[j]]; r <- hotel_rango_diario_15(p,fecha,id,semilla)
    for(cap in capacidades) {
      cupo <- floor(cap*r$n_dia+1e-10); dentro <- r$rango<=cupo
      max_acc <- sum(floor(cap*as.numeric(table(fecha))+1e-10))
      for(u in umbrales) {
        cl <- as.integer(p>=u & dentro)
        tp <- sum(y==1&cl==1); fp <- sum(y==0&cl==1); fn <- sum(y==1&cl==0); tn <- sum(y==0&cl==0)
        acciones <- tp+fp
        v(acciones<=max_acc,'Se excedio el cupo diario agregado.')
        for(ratio in ratios) {
          k <- k+1L; costo <- fp+ratio*fn
          filas[[k]] <- data.frame(candidato=j,modelo=met$modelo[j],variante=met$variante[j],
            umbral=u,regla=if(is.infinite(u))'sin_intervencion' else if(u==0)'top_k_diario' else 'umbral_con_cupo',
            capacidad=cap,c_fp=1,c_fn=ratio,n=length(y),positivos=sum(y),cupo_total=max_acc,acciones=acciones,
            tasa_accion=acciones/length(y),tp=tp,fp=fp,fn=fn,tn=tn,
            precision=div(tp,tp+fp),recall=div(tp,tp+fn),f1=div(2*tp,2*tp+fp+fn),especificidad=div(tn,tn+fp),
            accuracy=(tp+tn)/length(y),costo=costo,costo_por_1000=1000*costo/length(y),
            costo_sin_intervencion=ratio*sum(y),ahorro_vs_no_actuar=ratio*sum(y)-costo,
            roc_auc=met$roc_auc[j],pr_auc=met$pr_auc[j],log_loss=met$log_loss[j],brier=met$brier[j])
        }
      }
    }
  }
  grilla <- do.call(rbind,filas)
  # Seleccion: costo minimo. Empates: menos acciones, baseline si es empate
  # de costo global, menor log-loss, variante mas sencilla, mayor umbral.
  # El orden estable de modelos solo resuelve los empates residuales.
  mejor <- function(d) {
    d[order(d$costo,d$acciones,d$log_loss,match(d$variante,tipos),-d$umbral,match(d$modelo,modelos)),,drop=FALSE][1L,,drop=FALSE]
  }
  por_modelo <- list(); escenarios <- list(); z <- 0L; k <- 0L
  for(ratio in ratios) for(cap in capacidades) {
    a <- grilla[grilla$c_fn==ratio&grilla$capacidad==cap,,drop=FALSE]
    b <- mejor(a[a$modelo=='Baseline',,drop=FALSE]); s <- mejor(a[a$modelo!='Baseline',,drop=FALSE])
    ganador <- if(s$costo<b$costo) s else b
    k <- k+1L; escenarios[[k]] <- rbind(data.frame(rol='sistema_min_costo',ganador),data.frame(rol='baseline_misma_busqueda',b))
    for(nombre in modelos) {
      z <- z+1L; por_modelo[[z]] <- mejor(a[a$modelo==nombre,,drop=FALSE])
    }
  }
  por_modelo <- do.call(rbind,por_modelo); escenarios <- do.call(rbind,escenarios)
  principal <- por_modelo[por_modelo$c_fn==ratio_principal&por_modelo$capacidad==capacidad_principal,,drop=FALSE]
  principal <- principal[order(principal$costo,principal$log_loss),,drop=FALSE]
  ganador <- escenarios[escenarios$rol=='sistema_min_costo'&escenarios$c_fn==ratio_principal&escenarios$capacidad==capacidad_principal,,drop=FALSE]
  baseline <- escenarios[escenarios$rol=='baseline_misma_busqueda'&escenarios$c_fn==ratio_principal&escenarios$capacidad==capacidad_principal,,drop=FALSE]
  v(nrow(principal)==9L&&nrow(ganador)==1L&&nrow(baseline)==1L&&ganador$costo<=baseline$costo,'Seleccion incoherente.')
  detalle <- function(a,rol) {
    p <- probabilidades[[a$candidato]]; cl <- hotel_clase_politica_15(p,fecha,id,a$umbral,a$capacidad,semilla)
    v(sum(cl)==a$acciones&&sum(y==1&cl==1)==a$tp&&sum(y==0&cl==1)==a$fp,'Politica congelada no coincide con grilla.')
    d <- data.frame(rol=rol,modelo=a$modelo,variante=a$variante,id_fila=id,fecha_corte=fecha,hotel=x$hotel,y=y,probabilidad=p,accion=cl)
    diario <- do.call(rbind,lapply(split(seq_along(y),as.character(fecha)),function(ix) {
      cupo <- floor(a$capacidad*length(ix)+1e-10); ac <- sum(cl[ix]); v(ac<=cupo,'Cupo diario excedido.')
      fp <- sum(y[ix]==0&cl[ix]==1); fn <- sum(y[ix]==1&cl[ix]==0)
      data.frame(rol=rol,fecha_corte=fecha[ix[1]],n=length(ix),cupo=cupo,acciones=ac,positivos=sum(y[ix]),
        tp=sum(y[ix]==1&cl[ix]==1),fp=fp,fn=fn,costo=fp+a$c_fn*fn)
    }))
    list(pred=d,diario=diario)
  }
  det1 <- detalle(ganador,'sistema'); det0 <- detalle(baseline,'baseline')
  # Sensibilidad SIN volver a elegir el modelo ni el umbral principales.
  sens <- do.call(rbind,lapply(list(sistema=ganador,baseline=baseline),function(a) {
    do.call(rbind,lapply(capacidades,function(cap) {
      d <- grilla[grilla$candidato==a$candidato&grilla$umbral==a$umbral&grilla$capacidad==cap,,drop=FALSE]
      d
    }))
  }))
  sens$rol <- rep(c('sistema','baseline'),each=nrow(sens)/2)
  salida <- 'resultados/politica'; figuras <- 'figuras/politica'
  dir.create(salida,recursive=TRUE,showWarnings=FALSE); dir.create(figuras,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(salida,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(pond$metricas,'01_ponderado_metricas_folds.csv'); exportar(pond$resumen,'02_ponderado_configuraciones.csv')
  exportar(pond$oof,'03_ponderado_oof.csv'); exportar(diagpond,'04_ponderado_calibracion.csv')
  exportar(met,'05_metricas_variantes_politica.csv'); exportar(pr,'06_predicciones_variantes_politica.csv')
  exportar(bn,'07_bins_politica.csv'); exportar(grilla,'08_grilla_costos_capacidad.csv')
  exportar(por_modelo,'09_mejor_por_modelo_escenario.csv'); exportar(principal,'10_comparacion_escenario_principal.csv')
  exportar(escenarios,'11_sensibilidad_reoptimizada.csv'); exportar(sens,'12_sensibilidad_sistema_fijo.csv')
  exportar(rbind(data.frame(rol='sistema',ganador),data.frame(rol='baseline',baseline)),'13_sistema_seleccionado.csv')
  exportar(rbind(det1$pred,det0$pred),'14_predicciones_politica_seleccionada.csv')
  exportar(rbind(det1$diario,det0$diario),'15_control_capacidad_diaria.csv')
  ruta_pond <- file.path(salida,'modelo_logistica_ponderada.rds'); saveRDS(pond$modelo,ruta_pond)
  ruta_modelos <- c(cal$rutas_modelos,setNames(ruta_pond,nuevo))
  fuentes <- unique(c(names(cal$huellas),rc,rb,r14,'codigo/15_politica_operacional.R',ruta_pond,
    file.path('codigo',paste0(c('05_preprocesamiento_baseline','07_knn','08_svm_lineal','09_svm_radial','10_arbol_clasificacion','11_random_forest','12_boosting'),'.R'))))
  v(all(file.exists(fuentes))&&identical(unname(tools::md5sum(names(cal$huellas))),unname(cal$huellas)),'Fuentes modificadas durante politica.')
  huellas <- setNames(unname(tools::md5sum(fuentes)),fuentes)
  exportar(data.frame(archivo=fuentes,md5=unname(huellas)),'16_integridad_fuentes.csv')
  congelar <- function(a) list(modelo=a$modelo,variante=a$variante,umbral=a$umbral,regla=a$regla,
    capacidad=a$capacidad,c_fp=a$c_fp,c_fn=a$c_fn,calibrador=calibradores[[a$modelo]][[a$variante]],
    ruta_modelo=if(a$modelo=='Baseline') NULL else ruta_modelos[[a$modelo]],
    modelo_baseline=if(a$modelo=='Baseline') cal$baseline else NULL,semilla=semilla)
  # Guardar todas las decisiones, no las respuestas del test. No reentrenar despues.
  freeze <- list(version='15.1',sistema=congelar(ganador),baseline=congelar(baseline),
    escenario=list(c_fp=1,c_fn=ratio_principal,capacidad=capacidad_principal),
    resultados_politica=rbind(data.frame(rol='sistema',ganador),data.frame(rol='baseline',baseline)),
    huellas=huellas,md5_csv=dev$md5_csv,fechas=dev$fechas,semilla=semilla,
    cupo='floor(capacidad*n_dia), conjunto de ambos hoteles, sin traslado de cupos',
    desempate='llave determinista de id_fila y semilla; nunca usa y',
    costos='unidades relativas supuestas; TP/TN costo cero; no ahorro monetario observado')
  # Figuras en blanco, negro y grises. No se generan figuras de test.
  dibujar <- function() {
    grDevices::png(file.path(figuras,'01_costo_modelos.png'),width=1800,height=1200,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mar=c(5,12,4,2),col='black',col.axis='black',col.lab='black',col.main='black')
    d <- principal[nrow(principal):1L,]; graphics::barplot(d$costo_por_1000,names.arg=d$modelo,horiz=TRUE,las=1,
      col=ifelse(d$modelo==ganador$modelo,'grey25','grey70'),border='black',xlab='Costo por 1000 reservas (unidades relativas)',
      main='Politica: escenario FN:FP 10:1, cupo diario 10%')
    graphics::abline(v=1000*ratio_principal*sum(y)/length(y),lty=2,col='black')
    graphics::legend('bottomright','Sin intervencion',lty=2,col='black',text.col='black',bty='n',cex=.8)
  }
  dibujar()
  dibujar2 <- function() {
    grDevices::png(file.path(figuras,'02_calibracion_politica.png'),width=1600,height=1100,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mar=c(5,5,4,2),col='black',col.axis='black',col.lab='black',col.main='black')
    b <- bn[bn$candidato==ganador$candidato,,drop=FALSE]; d <- bn[bn$candidato==baseline$candidato,,drop=FALSE]
    lim <- max(.05,b$prob_media,b$frecuencia,d$prob_media,d$frecuencia)*1.06
    graphics::plot(NA,xlim=c(0,lim),ylim=c(0,lim),asp=1,xlab='Probabilidad media',ylab='Frecuencia observada',main='Calibracion en bloque de politica')
    graphics::abline(0,1,col='grey60',lty=3); graphics::lines(b$prob_media,b$frecuencia,type='b',pch=16,col='black')
    graphics::lines(d$prob_media,d$frecuencia,type='b',pch=1,col='grey45',lty=2)
    graphics::legend('topleft',c('Sistema seleccionado','Baseline','Identidad'),pch=c(16,1,NA),lty=c(1,2,3),
      col=c('black','grey45','grey60'),text.col='black',bty='n')
  }
  dibujar2()
  writeLines(c('ETAPA 15 - POLITICA OPERACIONAL',
    'Sensibilidad adicional de desbalance: Ridge ponderado, 5 y 10; grilla de 15 lambdas; pesos solo en entrenamiento.',
    'Correccion del logit por -log(peso) antes de calibrar. No garantiza calibracion. Extension exploratoria posterior a etapas 13/14, anterior a politica.',
    'Los 8 candidatos previos y sus calibradores no se reentrenan. Candidato ponderado ajustado con ajuste, calibrado con calibracion.',
    'Politica enero-febrero 2017: 4717 reservas con desenlaces maduros antes de test; una pendiente excluida en etapa 03.',
    'Cupo diario compartido entre establecimientos, floor(capacidad*n_dia), sin arrastre; desempate tecnico sin respuesta.',
    'Escenarios FN:FP 1,5,10,20 a 1; cupos 5,10,20%. Principal 10:1 y 10%; supuestos fijados antes de evaluar politica.',
    'Grilla finita de umbrales, top-k y no intervencion. Se selecciona menor costo observado, no optimo global.',
    'C=FP+c_FN*FN; TP y TN sin costo por simplificacion. No estima efecto causal ni beneficio monetario real de contactar.',
    'Empate de costo del mejor modelo y baseline: preferir baseline. Dentro de candidatos: menos acciones, log-loss, simplicidad y mayor umbral.',
    'Baseline tiene igual cupo, grilla y variantes, desempate reproducible. No se fuerza una intervencion si no conviene.',
    'Sensibilidad reoptimizada es exploratoria; sensibilidad fija conserva modelo, calibrador y umbral, cambia escenario/cupo.',
    'Metricas en politica se usan para seleccionar; no son estimacion independiente del sistema seleccionado.',
    'Test reservado: no se consulta ni se ajusta ninguna decision con sus resultados. No reajustar despues de congelar.',
    'Limitaciones: elegibilidad y cupos retrospectivos; sesgo posible por maduracion; datos historicos previamente conocidos.',
    '',capture.output(utils::sessionInfo())),file.path(salida,'17_registro_politica.txt'))
  saveRDS(freeze,file.path(salida,'sistema_congelado.rds'))
  cat('\n[OK] 9 candidatos | 3 variantes | 27 evaluaciones en politica | 12 escenarios.\n')
  print(principal[,c('modelo','variante','regla','umbral','acciones','tp','fp','fn','recall','costo','log_loss')],row.names=FALSE,digits=6)
  cat('\n[OK] Sistema seleccionado:',ganador$modelo,'| Variante:',ganador$variante,'| Umbral:',ganador$umbral,'\n')
  cat('[OK] Escenario principal: FN:FP 10:1 | Cupo diario 10% | Costo sistema:',ganador$costo,'| Baseline:',baseline$costo,'\n')
  cat('[OK] Acciones:',ganador$acciones,'| TP:',ganador$tp,'| FP:',ganador$fp,'| FN:',ganador$fn,'| TN:',ganador$tn,'\n')
  cat('[OK] Sistema congelado en',file.path(salida,'sistema_congelado.rds'),'\n')
  cat('POLITICA COMPLETADA. Sistema congelado. Test sin evaluar.\n')
  invisible(freeze)
}

if(isTRUE(getOption('hotel.ejecutar_15',TRUE))) hotel_ejecutar_15()
