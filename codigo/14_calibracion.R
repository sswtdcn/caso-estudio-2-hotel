# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 14: calibracion externa sobre octubre-noviembre 2016.
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 20.8 (bins, curva, Brier).
# Los modelos de etapas 06-12 y sus preprocesadores permanecen congelados.
# No se predice ni evalua politica o test. No se reentrena ningun clasificador.
# La seleccion de variante y politica se realizara en etapa 15, no aqui.

hotel_control_14 <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call.=FALSE)

hotel_cargar_funciones_14 <- function() {
  e <- new.env(parent=globalenv())
  etapas <- c('05_preprocesamiento_baseline','07_knn','08_svm_lineal',
    '09_svm_radial','10_arbol_clasificacion','11_random_forest','12_boosting')
  op <- setNames(as.list(rep(FALSE,length(etapas))),paste0('hotel.ejecutar_',substr(etapas,1,2)))
  anterior <- options(op); on.exit(options(anterior),add=TRUE)
  for (s in etapas) {
    ruta <- file.path('codigo',paste0(s,'.R'))
    hotel_control_14(file.exists(ruta),paste('Falta',ruta))
    if (s=='12_boosting') hotel_control_14(any(grepl('VERSION CORREGIDA 12.2',readLines(ruta,encoding='UTF-8'),fixed=TRUE)),
      'Usa el script 12.2 corregido como codigo/12_boosting.R.')
    source(ruta,local=e,encoding='UTF-8')
  }
  e
}

# Funcion reutilizable en etapas 15 y 16; no aprende parametros de x.
# Retorna las probabilidades tal como se definieron durante la validacion.
hotel_predecir_base_14 <- function(m, x, e) {
  if (identical(m$motor,'baseline')) return(rep(m$prevalencia,nrow(x)))
  a <- e$hotel_aplicar_pre(m$pre,x)
  hotel_control_14(identical(colnames(a$raw),m$columnas),'Columnas distintas del modelo guardado.')
  p <- switch(m$motor,
    glm_clasico=, glmnet_ridge={
      b <- m$coeficientes
      hotel_control_14(identical(names(b),c('(Intercept)',colnames(a$escalada)))&&all(is.finite(b)),'Coeficientes logisticos incompatibles.')
      stats::plogis(as.numeric(b[1]+a$escalada %*% b[-1L]))
    },
    FNN_kd_tree={
      v <- e$hotel_prob_knn(m$x,m$y,a$escalada,as.integer(m$k),m$fuerza)
      as.numeric(v[[m$variante]][,1L])
    },
    LiblineaR_type2=e$hotel_platt_predecir(m$platt,e$hotel_score_svm_lineal(m$modelo,a$escalada)),
    e1071_radial=e$hotel_platt_radial_predecir(m$platt,e$hotel_score_svm_radial(m$modelo,a$escalada)),
    rpart=e$hotel_prob_arbol(m,a$raw,m$fuerza)[[m$variante]],
    ranger=e$hotel_prob_rf(m,a$raw),
    xgboost=e$hotel_prob_xgb(m,a$raw),
    stop(paste('Motor desconocido:',m$motor),call.=FALSE))
  p <- as.numeric(p)
  hotel_control_14(length(p)==nrow(x)&&all(is.finite(p))&&all(p>=0&p<=1),'Probabilidades invalidas.')
  p
}

# Logit truncado solo como ENTRADA de los calibradores, no para modificar
# probabilidades crudas. Log-loss usa epsilon de etapa 05, por coherencia.
hotel_logit_14 <- function(p, eps=1e-6) stats::qlogis(pmin(pmax(p,eps),1-eps))

hotel_calibrador_14 <- function(p,y,tipo,eps=1e-6) {
  hotel_control_14(length(p)==length(y)&&all(is.finite(p))&&all(p>=0&p<=1)&&
    all(y%in%c(0,1))&&length(unique(y))==2L,'Datos de calibracion invalidos.')
  hotel_control_14(tipo%in%c('original','intercepto','sigmoide'),'Tipo de calibrador desconocido.')
  if(tipo=='original') return(list(tipo=tipo,a=0,b=1,eps=eps,estado='identidad'))
  z <- hotel_logit_14(p,eps); pi <- mean(y)
  # Si el score es constante, solo se puede aprender un riesgo constante.
  if(diff(range(z))<1e-10) return(list(tipo=tipo,a=stats::qlogis(pi),b=0,eps=eps,estado='constante'))
  # Correccion de nivel: pendiente fija 1, intercepto libre.
  ai <- stats::uniroot(function(a)mean(stats::plogis(a+z))-pi,c(-100,100),tol=1e-12)$root
  if(tipo=='intercepto') return(list(tipo=tipo,a=ai,b=1,eps=eps,estado='ajustado'))
  # Recalibracion logistica monotonica: pendiente no negativa.
  # Penalizacion numerica pequena centrada en b=1 para evitar divergencias.
  fuerza <- 1e-6
  perdida <- function(ab) {
    eta <- ab[1]+ab[2]*z
    mean(pmax(eta,0)+log1p(exp(-abs(eta)))-y*eta)+fuerza*(ab[2]-1)^2/2
  }
  grad <- function(ab) {r <- stats::plogis(ab[1]+ab[2]*z)-y; c(mean(r),mean(r*z)+fuerza*(ab[2]-1))}
  fit <- stats::optim(c(ai,1),perdida,grad,method='L-BFGS-B',lower=c(-Inf,0),
    control=list(maxit=2000,factr=1e5,pgtol=1e-9))
  hotel_control_14(fit$convergence==0L&&all(is.finite(fit$par))&&fit$par[2]>=0,'Calibrador sigmoid no convergio.')
  list(tipo=tipo,a=fit$par[1],b=fit$par[2],eps=eps,estado='ajustado')
}

hotel_aplicar_calibrador_14 <- function(m,p) {
  if(m$tipo=='original') return(p)
  q <- stats::plogis(m$a+m$b*hotel_logit_14(p,m$eps))
  hotel_control_14(length(q)==length(p)&&all(is.finite(q))&&all(q>=0&q<=1),'Recalibracion invalida.')
  q
}

# Bins de cuantiles con fronteras unicas, sin dividir empates. Hasta 10
# grupos. ECE se usa solo como diagnostico dependiente de los bins.
hotel_bins_14 <- function(y,p,k=10L) {
  q <- unique(as.numeric(stats::quantile(p,probs=seq(0,1,length.out=k+1L),type=1)))
  g <- if(length(q)==1L) rep(1L,length(p)) else cut(p,breaks=q,include.lowest=TRUE,labels=FALSE)
  do.call(rbind,lapply(sort(unique(g)),function(i){
    ix <- which(g==i)
    data.frame(bin=i,n=length(ix),positivos=sum(y[ix]),p_min=min(p[ix]),p_max=max(p[ix]),
      prob_media=mean(p[ix]),frecuencia=mean(y[ix]))
  }))
}

hotel_ejecutar_14 <- function() {
  v <- hotel_control_14
  v(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  paquetes <- c('glmnet','FNN','LiblineaR','e1071','rpart','ranger','xgboost')
  faltan <- paquetes[!vapply(paquetes,requireNamespace,logical(1),quietly=TRUE)]
  v(!length(faltan),paste('Faltan paquetes:',paste(faltan,collapse=', ')))
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  rd <- 'resultados/particion/desarrollo.rds'
  rc <- 'resultados/comparacion/08_configuraciones_seleccionadas.csv'
  rutas <- file.path('resultados',c('logistica','knn','svm_lineal','svm_radial','arbol','random_forest','boosting'),
    paste0('modelo_',c('logistica','knn','svm_lineal','svm_radial','arbol','random_forest','boosting'),'.rds'))
  fuentes <- c(rd,rp,rc,rutas)
  v(all(file.exists(fuentes)),paste('Faltan:',paste(fuentes[!file.exists(fuentes)],collapse=', ')))
  huellas <- unname(tools::md5sum(fuentes)); names(huellas) <- fuentes
  e <- hotel_cargar_funciones_14()
  dev <- readRDS(rd); pre <- readRDS(rp)
  v(identical(pre$md5_particion,unname(huellas[rd]))&&identical(dev$md5_csv,pre$md5_csv),'Particion/preprocesamiento incompatibles.')
  i <- dev$bloques$calibracion; a <- dev$bloques$ajuste; po <- dev$bloques$politica
  v(length(i)==6186L&&length(a)==38250L&&length(po)==4717L&&!anyDuplicated(c(i,a,po)), 'Bloques incompatibles.')
  meta <- dev$datos$metadatos[i,,drop=FALSE]
  x <- dev$datos$predictores[i,,drop=FALSE]; y <- dev$datos$respuesta[i]
  v(nrow(x)==length(y)&&all(y%in%c(0,1))&&length(unique(y))==2L&&!anyDuplicated(meta$id_fila),'Calibracion invalida.')
  v(all(meta$fecha_corte>=dev$fechas$inicio_calibracion&meta$fecha_corte<dev$fechas$fin_calibracion)&&
    all(meta$fecha_maduracion<dev$fechas$inicio_politica)&&all(dev$datos$metadatos$fecha_maduracion[a]<dev$fechas$inicio_calibracion),
    'Fuga temporal o etiquetas sin madurar.')
  v(identical(as.character(pre$ajuste_final$id),as.character(dev$datos$metadatos$id_fila[a])),'IDs del ajuste final incompatibles.')
  cfg <- utils::read.csv(rc,stringsAsFactors=FALSE)
  v(nrow(cfg)==8L&&!anyDuplicated(cfg$modelo)&&!anyNA(cfg$configuracion)&&cfg$modelo[1]=='Baseline','Configuraciones de etapa 13 invalidas.')
  modelos <- cfg$modelo
  tipos <- c('original','intercepto','sigmoide')
  # Comprobaciones sinteticas de orientacion, constantes y monotonicidad.
  pt <- rep(c(.01,.1,.5),each=100); yt <- c(rep(1,5),rep(0,95),rep(1,20),rep(0,80),rep(1,60),rep(0,40))
  ti <- hotel_calibrador_14(pt,yt,'intercepto'); ts <- hotel_calibrador_14(pt,yt,'sigmoide')
  tc <- hotel_calibrador_14(rep(.1,length(yt)),yt,'sigmoide')
  v(abs(mean(hotel_aplicar_calibrador_14(ti,pt))-mean(yt))<1e-8&&
    all(diff(hotel_aplicar_calibrador_14(ts,pt))>=-1e-12)&&
    all(abs(hotel_aplicar_calibrador_14(tc,pt)-mean(yt))<1e-10),'Fallo prueba sintetica de calibracion.')
  cat('[OK] Bloque de calibracion:',length(y),'| Positivos:',sum(y),'| Prevalencia:',round(100*mean(y),4),'%\n')
  cat('[OK] Pruebas sinteticas de calibracion y maduracion superadas.\n'); flush.console()
  tabla <- parametros <- pred <- bins <- list(); calibradores <- setNames(vector('list',8L),modelos)
  registros <- list(); z <- 0L
  for(j in seq_along(modelos)) {
    nombre <- modelos[j]; cat('Calibrando',nombre,'...\n'); flush.console()
    if(j==1L) {
      m <- list(motor='baseline',prevalencia=mean(pre$ajuste_final$y),configuracion=cfg$configuracion[j])
    } else {
      m <- readRDS(rutas[j-1L])
      v(identical(m$md5_preprocesamiento,unname(huellas[rp]))&&identical(m$md5_csv,pre$md5_csv)&&
        m$n_ajuste==38250L&&identical(m$pre,pre$ajuste_final$pre)&&
        identical(as.character(m$configuracion),as.character(cfg$configuracion[j])),paste('Modelo guardado incompatible:',nombre))
      if(j==2L) registros[[1L]] <- e$hotel_aplicar_pre(m$pre,x)$registro
    }
    p <- hotel_predecir_base_14(m,x,e)
    calibradores[[j]] <- setNames(vector('list',length(tipos)),tipos)
    for(t in tipos) {
      z <- z+1L; c1 <- hotel_calibrador_14(p,y,t); q <- hotel_aplicar_calibrador_14(c1,p)
      calibradores[[j]][[t]] <- c1
      b <- hotel_bins_14(y,q)
      v(sum(b$n)==length(y)&&sum(b$positivos)==sum(y),'Bins incompletos.')
      bins[[z]] <- data.frame(modelo=nombre,variante=t,b)
      tabla[[z]] <- data.frame(modelo=nombre,variante=t,evaluacion=if(t=='original')'fuera_ajuste_base'else'ajuste_calibrador',
        e$hotel_metricas(y,q),prob_media=mean(q),sesgo=mean(q)-mean(y),
        ece=sum(b$n*abs(b$prob_media-b$frecuencia))/length(y),n_bins=nrow(b))
      parametros[[z]] <- data.frame(modelo=nombre,variante=t,intercepto=c1$a,pendiente=c1$b,epsilon=c1$eps,estado=c1$estado)
      pred[[z]] <- data.frame(modelo=nombre,variante=t,id_fila=meta$id_fila,fecha_corte=meta$fecha_corte,y=y,probabilidad=q)
    }
    rm(m); invisible(gc(verbose=FALSE))
  }
  tabla <- do.call(rbind,tabla); parametros <- do.call(rbind,parametros); pred <- do.call(rbind,pred); bins <- do.call(rbind,bins)
  v(nrow(tabla)==24L&&nrow(pred)==24L*6186L,'Calibracion incompleta.')
  v(identical(huellas, setNames(unname(tools::md5sum(fuentes)),fuentes)), 'Archivos fuente modificados durante ejecucion.')
  salida <- 'resultados/calibracion'; figuras <- 'figuras/calibracion'
  dir.create(salida,recursive=TRUE,showWarnings=FALSE); dir.create(figuras,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(salida,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(tabla,'01_metricas_calibracion.csv'); exportar(parametros,'02_parametros_calibradores.csv')
  exportar(bins,'03_bins_calibracion.csv'); exportar(pred,'04_predicciones_calibracion.csv')
  exportar(registros[[1L]],'05_control_preprocesamiento.csv')
  exportar(data.frame(archivo=fuentes,md5=unname(huellas)),'06_integridad_fuentes.csv')
  # Objeto que usara etapa 15: variantes candidatas, NO seleccionadas.
  saveRDS(list(modelos=modelos,configuraciones=cfg$configuracion,rutas_modelos=setNames(rutas,modelos[-1L]),
    calibradores=calibradores,baseline=list(motor='baseline',prevalencia=mean(pre$ajuste_final$y),configuracion=cfg$configuracion[1L]),
    tipos=tipos,huellas=huellas,md5_csv=dev$md5_csv,fechas=dev$fechas,n_calibracion=length(y),
    prevalencia_calibracion=mean(y),semilla=pre$semilla),file.path(salida,'calibradores.rds'))
  # Figuras de diagnostico; las variantes ajustadas se muestran en SU muestra
  # de ajuste. La evaluacion independiente se realizara en politica.
  dibujar <- function() {
    grDevices::png(file.path(figuras,'01_curvas_calibracion.png'),width=2400,height=1400,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mfrow=c(2,4),mar=c(4,4,3,1),oma=c(2,0,3,0),col='black',col.axis='black',col.lab='black',col.main='black')
    for(nombre in modelos) {
      a <- bins[bins$modelo==nombre,,drop=FALSE]; lim <- max(.05,a$prob_media,a$frecuencia)*1.06
      graphics::plot(NA,xlim=c(0,lim),ylim=c(0,lim),xlab='Probabilidad media',ylab='Frecuencia observada',main=nombre,asp=1)
      graphics::abline(0,1,col='grey65',lty=3)
      for(k in seq_along(tipos)) {
        b <- a[a$variante==tipos[k],,drop=FALSE]
        graphics::lines(b$prob_media,b$frecuencia,col=c('black','grey45','black')[k],type='b',pch=c(16,1,17)[k],lty=c(1,2,3)[k])
      }
      graphics::legend('topleft',legend=c('Original','Intercepto','Sigmoide'),pch=c(16,1,17),lty=c(1,2,3),col=c('black','grey45','black'),text.col='black',bty='n',cex=.7)
    }
    graphics::mtext('Calibracion externa: diagnostico en bloque de ajuste de calibradores',outer=TRUE,side=3,line=1,font=2)
    graphics::mtext('Los ejes pueden variar por modelo. Los calibradores se evaluaran despues en politica.',outer=TRUE,side=1,line=.3,cex=.8)
  }
  dibujar()
  writeLines(c('ETAPA 14 - CALIBRACION EXTERNA', 'Modelos y preprocesamiento congelados; sin reentrenamiento.',
    'Calibracion: octubre-noviembre 2016, etiquetas maduras antes de politica. No se evalua politica ni test.',
    'Tres variantes por modelo: original, intercepto y sigmoide monotonica. Clip 1e-6 solo en entrada logit.',
    'Sigmoide: pendiente >=0, penalizacion numerica 1e-6 hacia pendiente 1. Score constante: prevalencia de calibracion.',
    'Baseline original = prevalencia de ajuste; baseline recalibrado = prevalencia de calibracion, referencia adicional.',
    'Las metricas de variantes ajustadas son diagnosticos dentro de muestra del calibrador; no se seleccionan aqui.',
    'Bins hasta diez por cuantiles sin dividir empates; ECE depende de bins. PR-AUC = average precision.',
    'SVM: se recalibran probabilidades de Platt interno, no se reajusta SVM ni se recupera ranking perdido por empates.',
    'Politica posterior: comparar variantes y capacidad con datos separados; mantener test cerrado.',
    'Sin tratamiento del desbalance en esta etapa. Costos pendientes. Semilla y procedencia preservadas.',
    '',capture.output(utils::sessionInfo())),file.path(salida,'07_registro_calibracion.txt'))
  cat('\n[OK] 8 modelos | 3 variantes por modelo | 24 diagnosticos.\n')
  print(tabla[,c('modelo','variante','log_loss','brier','prob_media','ece')],row.names=FALSE,digits=6)
  cat('[OK] Archivos en',salida,'| Figura en',figuras,'\n')
  cat('CALIBRACION COMPLETADA. Variantes candidatas guardadas. Politica y test sin evaluar.\n')
  invisible(tabla)
}

if(isTRUE(getOption('hotel.ejecutar_14',TRUE))) hotel_ejecutar_14()
