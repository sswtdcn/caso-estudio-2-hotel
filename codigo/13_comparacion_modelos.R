# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 13: comparacion pareada de modelos sobre validacion temporal OOF.
# Antecedente: Grupo 8, Trabajo R Est.R, etapa 20. Implementacion propia.
# No reentrena ni lee calibracion, politica o test. R base.
# PR-AUC = average precision (AP); log-loss con epsilon de etapa 05.
# SD y SE entre cuatro folds dependientes: descriptivos, no IC ni pruebas.

hotel_ejecutar_13 <- function() {
  verificar <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  rp <- 'resultados/preprocesamiento_baseline/preprocesamiento.rds'
  verificar(file.exists(rp)&&file.exists('codigo/05_preprocesamiento_baseline.R'),'Falta etapa 05.')
  e <- new.env(parent=globalenv())
  op <- options(hotel.ejecutar_05=FALSE); on.exit(options(op),add=TRUE)
  source('codigo/05_preprocesamiento_baseline.R',local=e,encoding='UTF-8')
  obj <- readRDS(rp)
  nombres <- c('Baseline','Logistica Ridge','KNN','SVM lineal','SVM radial','Arbol CART','Random Forest','XGBoost')
  carpetas <- c('preprocesamiento_baseline','logistica','knn','svm_lineal','svm_radial','arbol','random_forest','boosting')
  archivos <- c('07_baseline_oof.csv','04_logistica_oof.csv','04_knn_oof.csv','05_svm_lineal_oof.csv','05_svm_radial_oof.csv','04_arbol_oof.csv','04_random_forest_oof.csv','04_boosting_oof.csv')
  seleccion <- c(NA,'05_configuracion_seleccionada.csv','05_configuracion_seleccionada.csv','06_configuracion_seleccionada.csv','06_configuracion_seleccionada.csv','05_configuracion_seleccionada.csv','05_configuracion_seleccionada.csv','05_configuracion_seleccionada.csv')
  archivos_m <- c('05_baseline_folds.csv',rep('01_metricas_folds.csv',7))
  folds <- paste0('Fold_',1:4)
  verificar(identical(names(obj$folds),folds),'Folds de etapa 05 incompatibles.')
  referencia <- do.call(rbind,lapply(folds,function(f) {
    a <- obj$folds[[f]]$validacion
    data.frame(fold=f,id_fila=a$id,y=a$y,stringsAsFactors=FALSE)
  }))
  verificar(nrow(referencia)==26066L && sum(referencia$y)==736L && !anyDuplicated(referencia$id_fila) &&
    identical(as.integer(table(factor(referencia$fold,levels=folds))),c(3380L,6861L,9711L,6114L)), 'Referencia OOF invalida.')
  # Se conserva el orden canonico de etapa 05; no se juntan por posicion de filas.
  leer <- function(p) { verificar(file.exists(p),paste('Falta:',p)); utils::read.csv(p,stringsAsFactors=FALSE) }
  rutas <- character(); pred <- list(); met <- list(); glob <- list(); cfg <- list(); curvas <- list()
  campos <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','especificidad','accuracy')
  iguales <- function(a,b) isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=1e-7,check.attributes=FALSE))
  curva <- function(y,p) {
    o <- order(p,decreasing=TRUE); fin <- cumsum(rle(p[o])$lengths)
    tp <- cumsum(y[o]==1)[fin]; fp <- fin-tp
    data.frame(recall=c(0,tp/sum(y)),fpr=c(0,fp/sum(y==0)),precision=c(1,tp/fin),
      umbral=c(Inf,p[o][fin]))
  }
  for(i in seq_along(nombres)) {
    m <- nombres[i]; dir <- file.path('resultados',carpetas[i]); pth <- file.path(dir,archivos[i]); mtp <- file.path(dir,archivos_m[i])
    d <- leer(pth); prev <- leer(mtp); rutas <- c(rutas,pth,mtp)
    verificar(all(c('fold','id_fila','y','probabilidad','clase')%in%names(d))&&nrow(d)==nrow(referencia)&&!anyNA(d$id_fila)&&!anyDuplicated(d$id_fila),paste('OOF invalida:',m))
    ix <- match(referencia$id_fila,d$id_fila)
    verificar(!anyNA(ix),paste('IDs distintos:',m)); d <- d[ix,,drop=FALSE]
    verificar(all(d$fold==referencia$fold)&&all(d$y==referencia$y)&&all(is.finite(d$probabilidad))&&all(d$probabilidad>=0&d$probabilidad<=1)&&all(d$clase==as.integer(d$probabilidad>=.5)),paste('Etiquetas, folds o probabilidades incompatibles:',m))
    id <- 'Prevalencia entrenamiento'
    if(i>1L) {
      sp <- file.path(dir,seleccion[i]); s <- leer(sp); rutas <- c(rutas,sp)
      verificar(nrow(s)==1L&&'configuracion'%in%names(s)&&!is.na(s$configuracion)&&'configuracion'%in%names(d)&&!anyNA(d$configuracion)&&all(d$configuracion==s$configuracion),paste('Configuracion OOF distinta:',m))
      id <- as.character(s$configuracion)
      prev <- prev[prev$configuracion==id,,drop=FALSE]
      # La etiqueta del candidato logistico se toma del archivo, no de un supuesto.
      if(i==2L) { m <- if(grepl('ridge',id,ignore.case=TRUE)) 'Logistica Ridge' else 'Logistica clasica'; nombres[i] <- m }
    }
    verificar(nrow(prev)==4L&&setequal(prev$fold,folds)&&all(campos%in%names(prev)),paste('Metricas previas incompletas:',m))
    cfg[[i]] <- data.frame(modelo=m,configuracion=id,archivo_oof=pth,stringsAsFactors=FALSE)
    pred[[i]] <- data.frame(modelo=m,configuracion=id,referencia,probabilidad=d$probabilidad,clase=d$clase,stringsAsFactors=FALSE)
    met[[i]] <- do.call(rbind,lapply(folds,function(f) {
      a <- d[d$fold==f,,drop=FALSE]; b <- prev[prev$fold==f,,drop=FALSE]
      verificar(sum(a$y)>0L && sum(a$y==0)>0L,paste('Fold sin ambas clases:',m,f))
      z <- e$hotel_metricas(a$y,a$probabilidad,a$clase)
      verificar(all(vapply(campos,function(v) iguales(z[[v]],b[[v]]),logical(1))),paste('Metricas no reproducidas:',m,f))
      data.frame(modelo=m,configuracion=id,fold=f,z,stringsAsFactors=FALSE)
    }))
    glob[[i]] <- data.frame(modelo=m,configuracion=id,e$hotel_metricas(d$y,d$probabilidad,d$clase),stringsAsFactors=FALSE)
    curvas[[i]] <- do.call(rbind,lapply(folds,function(f) {
      a <- d[d$fold==f,,drop=FALSE]; data.frame(modelo=m,fold=f,curva(a$y,a$probabilidad),stringsAsFactors=FALSE)
    }))
    cat('[OK]',m,'| IDs, etiquetas, folds y metricas reproducidos.\n')
  }
  pred <- do.call(rbind,pred); met <- do.call(rbind,met); glob <- do.call(rbind,glob); cfg <- do.call(rbind,cfg); curvas <- do.call(rbind,curvas)
  verificar(nrow(met)==32L&&nrow(pred)==208528L,'Comparacion incompleta.')
  resumir <- function(x) {
    x <- x[is.finite(x)]; n <- length(x)
    c(media=if(n)mean(x)else NA_real_,sd=if(n>1L)stats::sd(x)else NA_real_,se=if(n>1L)stats::sd(x)/sqrt(n)else NA_real_,n_validos=n)
  }
  resumen <- do.call(rbind,lapply(nombres,function(m) {
    a <- met[met$modelo==m,,drop=FALSE]; z <- data.frame(modelo=m,configuracion=a$configuracion[1])
    for(v in campos) { s <- resumir(a[[v]]); for(n in names(s)) z[[paste(v,n,sep='_')]] <- unname(s[n]) }
    z$costo <- NA_real_; z
  }))
  # Diferencias pareadas: valores positivos SIEMPRE favorecen al candidato.
  base <- met[met$modelo=='Baseline',,drop=FALSE]
  delta <- do.call(rbind,lapply(nombres,function(m) {
    a <- met[met$modelo==m,,drop=FALSE]; b <- base[match(a$fold,base$fold),,drop=FALSE]
    data.frame(modelo=m,fold=a$fold,delta_roc_auc=a$roc_auc-b$roc_auc,delta_pr_auc=a$pr_auc-b$pr_auc,
      mejora_log_loss=b$log_loss-a$log_loss,mejora_brier=b$brier-a$brier)
  }))
  dif <- c('delta_roc_auc','delta_pr_auc','mejora_log_loss','mejora_brier')
  estabilidad <- do.call(rbind,lapply(nombres,function(m) do.call(rbind,lapply(dif,function(v) {
    a <- delta[delta$modelo==m,v]; s <- resumir(a)
    data.frame(modelo=m,metrica=v,media=s[['media']],sd=s[['sd']],se_descriptivo=s[['se']],
      minimo=min(a),maximo=max(a),folds_mejora=sum(a>1e-12),folds_empate=sum(abs(a)<=1e-12),folds_peor=sum(a< -1e-12))
  }))))
  resumen <- resumen[order(resumen$log_loss_media,-resumen$pr_auc_media),,drop=FALSE]
  tabla <- resumen[,c('modelo','configuracion','roc_auc_media','pr_auc_media','log_loss_media','precision_media','recall_media','f1_media','costo','brier_media','precision_n_validos')]
  # Costos ilustrativos al umbral diagnostico 0.5; NO seleccionan politica.
  # C_FP=1; variar C_FN. No son costos observados ni moneda.
  costos <- do.call(rbind,lapply(c(1,5,10,20),function(r) {
    data.frame(modelo=glob$modelo,c_fp=1,c_fn=r,umbral=.5,fp=glob$fp,fn=glob$fn,
      alertas=glob$tp+glob$fp,costo_total=glob$fp+r*glob$fn,
      costo_por_1000=1000*(glob$fp+r*glob$fn)/glob$n)
  }))
  # La tabla oficial se completara con costos/umbral validados posteriormente.
  carpeta <- 'resultados/comparacion'; figs <- 'figuras/comparacion'
  dir.create(carpeta,recursive=TRUE,showWarnings=FALSE); dir.create(figs,recursive=TRUE,showWarnings=FALSE)
  exportar <- function(d,n) utils::write.csv(d,file.path(carpeta,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(met,'01_metricas_folds.csv'); exportar(resumen,'02_resumen_modelos.csv'); exportar(tabla,'03_tabla_obligatoria_preliminar.csv')
  exportar(delta,'04_diferencias_pareadas.csv'); exportar(estabilidad,'05_estabilidad_vs_baseline.csv'); exportar(glob,'06_metricas_oof_global.csv')
  exportar(pred,'07_predicciones_oof_comunes.csv'); exportar(cfg,'08_configuraciones_seleccionadas.csv'); exportar(costos,'09_costos_diagnosticos.csv')
  exportar(curvas,'10_puntos_curvas_roc_pr.csv'); exportar(data.frame(archivo=rutas,md5=unname(tools::md5sum(rutas))),'11_integridad_fuentes.csv')
  # Graficos en blanco y negro; cada curva se calcula dentro de un fold.
  cols <- c('gray55','black','gray25','gray40','gray60','gray75','gray20','gray10')
  tipos <- c('dashed','solid','dotted','dotdash','longdash','twodash','13','44'); names(cols)<-names(tipos)<-nombres
  graf_curvas <- function(tipo) {
    grDevices::png(file.path(figs,paste0(if(tipo=='roc')'01' else '02','_curvas_',tipo,'_folds.png')),width=1800,height=1500,res=180,bg='white')
    on.exit(grDevices::dev.off(),add=TRUE)
    graphics::layout(matrix(c(1,2,3,4,5,5),nrow=3,byrow=TRUE),heights=c(1,1,.28))
    graphics::par(mar=c(4,4,2.6,1),col='black',col.axis='black',col.lab='black',col.main='black',fg='black',bg='white')
    for(f in folds) {
      a <- curvas[curvas$fold==f,,drop=FALSE]; prev <- base$prevalencia[match(f,base$fold)]
      if(tipo=='roc') {
        graphics::plot(NA,xlim=c(0,1),ylim=c(0,1),xlab='Tasa de falsos positivos',ylab='Sensibilidad',main=f); graphics::abline(0,1,col='gray70',lty=2)
      } else {
        graphics::plot(NA,xlim=c(0,1),ylim=c(0,1),xlab='Recall',ylab='Precision',main=f); graphics::abline(h=prev,col='gray70',lty=2)
      }
      for(m in nombres) {
        b <- a[a$modelo==m,,drop=FALSE]
        if(tipo=='roc') graphics::lines(b$fpr,b$recall,col=cols[m],lty=tipos[m],lwd=1.5) else graphics::lines(b$recall,b$precision,type='S',col=cols[m],lty=tipos[m],lwd=1.5)
      }
    }
    graphics::par(mar=rep(0,4)); graphics::plot.new(); graphics::legend('center',legend=nombres,col=cols[nombres],lty=tipos[nombres],lwd=1.6,ncol=4,bty='n',cex=.8,text.col='black')
  }
  graf_curvas('roc'); graf_curvas('pr')
  graf_metricas <- function() {
    grDevices::png(file.path(figs,'03_metricas_media_sd.png'),width=1800,height=1250,res=180,bg='white'); on.exit(grDevices::dev.off(),add=TRUE)
    graphics::par(mfrow=c(2,2),mar=c(4,9,2.5,1),las=1,col.axis='black',col.lab='black',col.main='black',fg='black')
    for(v in c('roc_auc','pr_auc','log_loss','brier')) {
      a <- resumen[rev(seq_len(nrow(resumen))),,drop=FALSE]; x <- a[[paste0(v,'_media')]]; s <- a[[paste0(v,'_sd')]]; y <- seq_along(x)
      lim <- range(c(x-s,x+s),finite=TRUE); lim[1]<-max(0,lim[1]); if(diff(lim)==0) lim<-lim+c(-.01,.01)
      graphics::plot(x,y,xlim=lim,ylim=c(.5,length(y)+.5),yaxt='n',ylab='',xlab='Media y +/- 1 SD entre folds',main=v,pch=19)
      graphics::axis(2,at=y,labels=a$modelo,las=1,cex.axis=.75); graphics::segments(pmax(0,x-s),y,x+s,y,col='gray40',lwd=2); graphics::points(x,y,pch=19)
      graphics::abline(v=resumen[resumen$modelo=='Baseline',paste0(v,'_media')],lty=2,col='gray55')
    }
  }
  graf_metricas()
  writeLines(c('ETAPA 13 - COMPARACION TEMPORAL PAREADA',
    '8 referencias/candidatos, 4 folds comunes, 26066 filas OOF por modelo, 736 positivas.',
    'Se verifican IDs, etiquetas, folds, configuraciones y metricas frente a exportaciones anteriores.',
    'PR-AUC = average precision, empates agrupados. Log-loss natural, epsilon 1e-15.',
    'Resumen principal: promedio no ponderado de folds. Precision NA sin alertas; se informa n valido.',
    'SD/SE y diferencias pareadas son descriptivos: folds temporales dependientes, seleccion previa de hiperparametros.',
    'OOF global secundario: mezcla periodos y escalas de score; no equivale a media de folds.',
    'Curvas ROC y PR por fold, sin promediar curvas incompatibles. No son resultados de test.',
    'Costos ilustrativos al umbral 0.5: C_FP=1, C_FN=1,5,10,20. No son datos del hotel.',
    'Costo de tabla principal pendiente de politica por costos/capacidad. No se elige sistema final.',
    'No se reentrena ni se leen datos de calibracion, politica o test. Sin evaluacion nueva de balanceo.',
    paste('MD5 preprocesamiento:',unname(tools::md5sum(rp))), '',capture.output(utils::sessionInfo())),file.path(carpeta,'12_registro_comparacion.txt'))
  cat('\n[OK] 8 modelos | 4 folds | 32 filas de metricas | 26066 OOF por modelo.\n')
  print(tabla[,c('modelo','roc_auc_media','pr_auc_media','log_loss_media','brier_media','recall_media')],row.names=FALSE,digits=7)
  cat('\nDiferencia de Log-loss frente al baseline (positiva = mejora):\n')
  print(estabilidad[estabilidad$metrica=='mejora_log_loss',c('modelo','media','sd','folds_mejora','folds_empate','folds_peor')],row.names=FALSE,digits=6)
  cat('[OK] Archivos en',carpeta,'| 3 figuras en',figs,'\n')
  cat('COMPARACION COMPLETADA. Calibracion, politica y test sin evaluar.\n')
  invisible(tabla)
}
if(isTRUE(getOption('hotel.ejecutar_13',TRUE))) hotel_ejecutar_13()
