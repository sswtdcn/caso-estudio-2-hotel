# Proyecto integrador: cancelaciones tardias e inasistencias hoteleras.
# Etapa 05: preprocesamiento por fold y baseline probabilistico. R base.
# Antecedente: Grupo 8, Trabajo R Est.R, etapas 6 y 8; implementacion propia.
# Ejecutar desde la raiz del proyecto. No consulta calibracion, politica ni test.
# Para reutilizar solo las funciones: options(hotel.ejecutar_05 = FALSE) antes de source().

hotel_verificar <- function(ok, msg) {
  if (!isTRUE(ok)) stop(msg, call. = FALSE)
}

hotel_numericas <- c('lead_time','adults','children','babies')
hotel_predictores <- c('hotel','lead_time','arrival_date_month','adults','children','babies',
  'meal','market_segment','distribution_channel','is_repeated_guest','reserved_room_type','customer_type')

# Aprende exclusivamente de X de entrenamiento; no recibe la respuesta.
hotel_aprender_pre <- function(x) {
  hotel_verificar(identical(names(x), hotel_predictores) && nrow(x)>1L,
                  'Esquema de entrenamiento incorrecto.')
  numericas <- list(); categoricas <- list(); descartadas <- character()
  for (v in names(x)) {
    if (v %in% hotel_numericas) {
      z <- x[[v]]
      hotel_verificar(is.numeric(z) && all(is.finite(z[!is.na(z)])), paste('Numerica invalida:',v))
      hotel_verificar(any(!is.na(z)), paste('Numerica sin observaciones:',v))
      med <- stats::median(z, na.rm=TRUE)
      z[is.na(z)] <- med
      s <- stats::sd(z)
      numericas[[v]] <- list(mediana=med, media=mean(z), sd=s, conservar=is.finite(s)&&s>0)
      if (!numericas[[v]]$conservar) descartadas <- c(descartadas,v)
    } else {
      z <- as.character(x[[v]])
      # Categorias faltantes observadas se conservan como nivel propio.
      hotel_verificar(!any(z=='__FALTANTE__',na.rm=TRUE), 'Colision con etiqueta reservada.')
      z[is.na(z)] <- '__FALTANTE__'
      frec <- table(z)
      # Referencia: nivel mas frecuente en entrenamiento, desempate alfabetico.
      niv <- names(frec)[order(-as.numeric(frec),names(frec),method='radix')]
      categoricas[[v]] <- list(niveles=niv, referencia=niv[1], dummies=niv[-1L])
      if (length(niv)==1L) descartadas <- c(descartadas,v)
    }
  }
  nombres <- unlist(lapply(names(x), function(v) {
    if (v %in% hotel_numericas) {
      if (numericas[[v]]$conservar) v else character(0)
    } else {
      lev <- categoricas[[v]]$dummies
      if (length(lev)) paste0(v,'__',lev) else character(0)
    }
  }), use.names=FALSE)
  hotel_verificar(length(nombres)>0 && !anyDuplicated(nombres),'Columnas de diseno invalidas.')
  list(numericas=numericas,categoricas=categoricas,columnas=nombres,descartadas=descartadas,
       variables=names(x),n_entrenamiento=nrow(x))
}

# Aplica parametros congelados, sin aprender nada de las filas nuevas.
# Nivel no visto: referencia de entrenamiento (fallback explicito, registrado).
# Escala solo variables numericas; dummies permanecen en 0/1.
hotel_aplicar_pre <- function(pre,x) {
  hotel_verificar(identical(names(x),pre$variables),'Esquema de aplicacion incorrecto.')
  n <- nrow(x); p <- length(pre$columnas)
  raw <- matrix(0,n,p,dimnames=list(NULL,pre$columnas)); escalada <- raw
  registro <- data.frame(variable=names(x), faltantes=0L, niveles_no_vistos=0L)
  for (j in seq_along(x)) {
    v <- names(x)[j]; z <- x[[v]]; registro$faltantes[j] <- sum(is.na(z))
    if (v %in% hotel_numericas) {
      a <- pre$numericas[[v]]
      hotel_verificar(is.numeric(z)&&all(is.finite(z[!is.na(z)])),paste('Numerica invalida:',v))
      z[is.na(z)] <- a$mediana
      if (a$conservar) {raw[,v] <- z; escalada[,v] <- (z-a$media)/a$sd}
    } else {
      a <- pre$categoricas[[v]]; z <- as.character(z)
      hotel_verificar(!any(z=='__FALTANTE__',na.rm=TRUE),'Colision con etiqueta reservada.')
      z[is.na(z)] <- '__FALTANTE__'
      nuevo <- !(z %in% a$niveles); registro$niveles_no_vistos[j] <- sum(nuevo)
      z[nuevo] <- a$referencia
      for (k in a$dummies) {
        nom <- paste0(v,'__',k); raw[,nom] <- as.numeric(z==k); escalada[,nom] <- raw[,nom]
      }
    }
  }
  hotel_verificar(all(is.finite(raw))&&all(is.finite(escalada))&&identical(colnames(raw),colnames(escalada)),
                  'Matrices no finitas o desalineadas.')
  list(raw=raw,escalada=escalada,registro=registro)
}

# Metricas binarias reutilizables. PR-AUC = average precision por escalones,
# agrupando empates; no interpolacion trapezoidal. ROC-AUC por rangos medios.
# Log-loss: log natural, probabilidades recortadas solo para esta metrica.
# Costo no se reporta hasta declarar costos relativos y politica.
hotel_metricas <- function(y,p,clase=as.integer(p>=0.5),c_fp=NA_real_,c_fn=NA_real_) {
  hotel_verificar(length(y)>0 && length(y)==length(p) && length(y)==length(clase) &&
    !anyNA(y)&&all(y %in% c(0,1))&&all(is.finite(p))&&all(p>=0&p<=1)&&
    !anyNA(clase)&&all(clase %in% c(0,1)), 'Entradas invalidas de metricas.')
  hotel_verificar((is.na(c_fp)&&is.na(c_fn)) || (is.finite(c_fp)&&is.finite(c_fn)&&c_fp>=0&&c_fn>=0),
    'Costos invalidos: declarar ambos o ninguno.')
  n <- length(y); pos <- sum(y==1); neg <- n-pos
  tp <- sum(y==1 & clase==1); fp <- sum(y==0 & clase==1)
  fn <- sum(y==1 & clase==0); tn <- sum(y==0 & clase==0)
  div <- function(a,b) if(b>0) a/b else NA_real_
  auc <- if(pos>0&&neg>0) (sum(rank(p,ties.method='average')[y==1])-pos*(pos+1)/2)/(pos*neg) else NA_real_
  ap <- NA_real_
  if(pos>0 && neg>0) {
    o <- order(p,decreasing=TRUE); fin <- cumsum(rle(p[o])$lengths)
    tps <- cumsum(y[o]==1)[fin]; rec <- tps/pos
    ap <- sum(diff(c(0,rec))*(tps/fin))
  }
  pp <- pmin(pmax(p,1e-15),1-1e-15)
  data.frame(n=n,positivos=pos,prevalencia=pos/n,roc_auc=auc,pr_auc=ap,
    log_loss=-mean(y*log(pp)+(1-y)*log1p(-pp)),brier=mean((p-y)^2),
    precision=div(tp,tp+fp),recall=div(tp,tp+fn),f1=div(2*tp,2*tp+fp+fn),
    especificidad=div(tn,tn+fp),accuracy=(tp+tn)/n,tp=tp,fp=fp,fn=fn,tn=tn,
    costo=c_fp*fp+c_fn*fn)
}

hotel_ejecutar_05 <- function() {
  hotel_verificar(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre primero el proyecto .Rproj.')
  ruta <- 'resultados/particion/desarrollo.rds'
  hotel_verificar(file.exists(ruta),'Falta desarrollo.rds: ejecuta 03 primero.')
  e <- new.env(parent=baseenv()); source('codigo/01_configuracion.R',local=e,encoding='UTF-8')
  cfg <- e$config; obj <- readRDS(ruta)
  hotel_verificar(identical(obj$md5_csv,cfg$md5_esperado)&&identical(obj$semilla,cfg$semilla),
    'La particion no coincide con la configuracion.')
  i <- obj$bloques$ajuste
  hotel_verificar(length(i)==38250L&&!anyNA(i)&&!anyDuplicated(i)&&
    !length(intersect(i,c(obj$bloques$calibracion,obj$bloques$politica))), 'Bloque ajuste invalido.')
  x <- obj$datos$predictores[i,,drop=FALSE]; y <- obj$datos$respuesta[i]
  m <- obj$datos$metadatos[i,,drop=FALSE]
  hotel_verificar(identical(names(x),hotel_predictores)&&nrow(x)==length(y)&&nrow(m)==length(y)&&
    !anyDuplicated(m$id_fila)&&!anyNA(y)&&all(y %in% c(0,1))&&sum(y)==974L,
    'Datos de ajuste no coinciden con EDA aprobado.')
  hotel_verificar(all(m$fecha_corte<obj$fechas$inicio_calibracion)&&
    all(m$fecha_maduracion<obj$fechas$inicio_calibracion),'Fuga temporal en ajuste final.')
  folds <- obj$folds; fechas <- obj$fechas; hash_fuente <- obj$md5_csv
  # Remapear indices de desarrollo a indices locales del bloque de ajuste.
  for(k in seq_along(folds)) {
    folds[[k]]$entrenamiento <- match(folds[[k]]$entrenamiento,i)
    folds[[k]]$validacion <- match(folds[[k]]$validacion,i)
  }
  rm(obj)
  hotel_verificar(length(folds)==4L&&!anyDuplicated(unlist(lapply(folds,function(f)f$validacion))),
    'Folds invalidos o ventanas superpuestas.')
  esperado_tr <- c(9161,12390,19221,28890); esperado_va <- c(3380,6861,9711,6114)
  esperado_pos_tr <- c(187,287,616,822); esperado_pos_va <- c(95,331,212,98)
  preparados <- list(); resumen <- list(); oof <- list(); met <- list(); reg <- list(); pars <- list(); niveles <- list()
  for(k in seq_along(folds)) {
    f <- folds[[k]]; nombre <- names(folds)[k]; tr <- f$entrenamiento; va <- f$validacion
    hotel_verificar(!anyNA(c(tr,va))&&!anyDuplicated(c(tr,va))&&length(tr)==esperado_tr[k]&&
      length(va)==esperado_va[k]&&sum(y[tr])==esperado_pos_tr[k]&&sum(y[va])==esperado_pos_va[k]&&
      max(m$fecha_maduracion[tr])<f$inicio_validacion&&max(m$fecha_corte[tr])<min(m$fecha_corte[va]),
      paste('Fold incompatible:',nombre))
    pre <- hotel_aprender_pre(x[tr,,drop=FALSE]); a <- hotel_aplicar_pre(pre,x[tr,,drop=FALSE]); b <- hotel_aplicar_pre(pre,x[va,,drop=FALSE])
    hotel_verificar(sum(a$registro$niveles_no_vistos)==0&&identical(colnames(a$raw),colnames(b$raw)),
      paste('Error de codificacion:',nombre))
    for(v in hotel_numericas) if(pre$numericas[[v]]$conservar) {
      hotel_verificar(abs(mean(a$escalada[,v]))<1e-8&&abs(stats::sd(a$escalada[,v])-1)<1e-8,
        paste('Escala incorrecta:',nombre,v))
    }
    # No se reequilibra ninguna particion. La prevalencia de entrenamiento es el baseline.
    p0 <- mean(y[tr]); prob <- rep(p0,length(va)); clase <- as.integer(prob>=0.5)
    mt <- hotel_metricas(y[va],prob,clase)
    hotel_verificar(abs(mt$roc_auc-0.5)<1e-10&&abs(mt$pr_auc-mean(y[va]))<1e-10,
      'Baseline constante incoherente.')
    met[[k]] <- data.frame(fold=nombre,p_entrenamiento=p0,mt)
    oof[[k]] <- data.frame(fold=nombre,id_fila=m$id_fila[va],fecha_corte=m$fecha_corte[va],
      y=y[va],probabilidad=prob,clase=clase)
    resumen[[k]] <- data.frame(fold=nombre,n_entrenamiento=length(tr),n_validacion=length(va),
      columnas=ncol(a$raw),predictores_constantes=length(pre$descartadas),
      faltantes_entrenamiento=sum(a$registro$faltantes),faltantes_validacion=sum(b$registro$faltantes),
      niveles_no_vistos_validacion=sum(b$registro$niveles_no_vistos))
    reg[[k]] <- rbind(data.frame(fold=nombre,conjunto='entrenamiento',a$registro),
      data.frame(fold=nombre,conjunto='validacion',b$registro))
    pars[[k]] <- do.call(rbind,lapply(names(pre$numericas),function(v) {
      z <- pre$numericas[[v]]; data.frame(fold=nombre,variable=v,mediana=z$mediana,media=z$media,sd=z$sd,conservar=z$conservar)
    }))
    niveles[[k]] <- do.call(rbind,lapply(names(pre$categoricas),function(v) {
      z <- pre$categoricas[[v]]; data.frame(fold=nombre,variable=v,nivel=z$niveles,referencia=z$niveles==z$referencia)
    }))
    preparados[[nombre]] <- list(pre=pre,entrenamiento=list(raw=a$raw,escalada=a$escalada,y=y[tr],id=m$id_fila[tr]),
      validacion=list(raw=b$raw,escalada=b$escalada,y=y[va],id=m$id_fila[va]),
      inicio_validacion=f$inicio_validacion,fin_validacion_exclusivo=f$fin_validacion_exclusivo)
  }
  # Preparador de ajuste final, separado de los folds; solo para futuro modelo congelado.
  final <- hotel_aprender_pre(x); af <- hotel_aplicar_pre(final,x)
  tabla <- do.call(rbind,met); pred <- do.call(rbind,oof)
  hotel_verificar(nrow(pred)==26066L&&!anyDuplicated(pred$id_fila)&&sum(pred$y)==736L,'OOF incompleto.')
  columnas_metricas <- c('roc_auc','pr_auc','log_loss','brier','precision','recall','f1','especificidad','accuracy','costo')
  resumen_metricas <- do.call(rbind,lapply(columnas_metricas,function(v) {
    z <- tabla[[v]]; z <- z[!is.na(z)]; n <- length(z)
    data.frame(metrica=v,media_folds=if(n)mean(z)else NA_real_,sd_folds=if(n>1)stats::sd(z)else NA_real_,
      se_descriptivo=if(n>1)stats::sd(z)/sqrt(n)else NA_real_,folds_definidos=n)
  }))
  # Agrupar predicciones de distintos folds cambia el significado de las AUC:
  # se reportan solo como resumen OOF secundario, no como criterio principal.
  global <- hotel_metricas(pred$y,pred$probabilidad,pred$clase)
  salida <- file.path(cfg$ruta_resultados,'preprocesamiento_baseline')
  dir.create(salida,recursive=TRUE,showWarnings=FALSE)
  hotel_verificar(dir.exists(salida),'No se pudo crear carpeta de resultados.')
  exportar <- function(d,n) utils::write.csv(d,file.path(salida,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exportar(do.call(rbind,resumen),'01_resumen_preprocesamiento.csv')
  exportar(do.call(rbind,reg),'02_control_aplicacion.csv')
  exportar(do.call(rbind,pars),'03_parametros_numericos.csv')
  exportar(do.call(rbind,niveles),'04_niveles_categoricos.csv')
  exportar(tabla,'05_baseline_folds.csv'); exportar(resumen_metricas,'06_baseline_resumen.csv')
  exportar(pred,'07_baseline_oof.csv'); exportar(global,'08_baseline_oof_global.csv')
  saveRDS(list(folds=preparados,ajuste_final=list(pre=final,raw=af$raw,escalada=af$escalada,
    y=y,id=m$id_fila,prevalencia=mean(y)),fechas=fechas,md5_csv=hash_fuente,
    md5_particion=unname(tools::md5sum(ruta)),semilla=cfg$semilla),file.path(salida,'preprocesamiento.rds'))
  writeLines(c('ETAPA 05 - PREPROCESAMIENTO Y BASELINE',
    'Se utilizaron exclusivamente las filas de ajuste; sin consultar calibracion, politica ni test.',
    'Imputacion numerica por mediana de entrenamiento; categorias faltantes observadas como nivel.',
    'Nivel nuevo se asigna a referencia mas frecuente del entrenamiento; registrar y monitorear.',
    'Dummies con referencia; se descartan columnas constantes aprendidas en entrenamiento.',
    'Matrices raw y escaladas: z-score solo en numericas, dummies 0/1.',
    'No se eliminan reservas ni se reequilibran clases. Balanceo eventual solo en entrenamiento.',
    'Baseline constante por prevalencia de cada entrenamiento; clase con umbral 0.5 provisional.',
    'PR-AUC por average precision con empates agrupados; log-loss natural, epsilon 1e-15.',
    'Precision indefinida cuando no hay alertas: NA. Costo pendiente de fijar politica y costos.',
    'SD y SE entre folds son descriptivos; no constituyen intervalos de confianza formales.',
    'El preprocesador final no participa en validacion cruzada. No se ajustan modelos en esta etapa.',
    'OOF agrupado secundario: probabilidades constantes diferentes por periodo pueden alterar AUC.',
    '',capture.output(utils::sessionInfo())),file.path(salida,'09_registro_etapa05.txt'))
  cat('[OK] 4 folds procesados de forma independiente. Sin reequilibrio.\n')
  print(tabla[,c('fold','p_entrenamiento','roc_auc','pr_auc','log_loss','brier','recall')],row.names=FALSE,digits=6)
  cat('[OK] Predicciones OOF:',nrow(pred),'| Positivos:',sum(pred$y),'\n')
  cat('[OK] Ajuste final:',nrow(af$raw),'| Prevalencia:',round(100*mean(y),4),'%\n')
  cat('[OK] Archivos en',salida,'\n')
  cat('PREPROCESAMIENTO Y BASELINE COMPLETADOS. Pendiente modelos.\n')
  invisible(tabla)
}

if (isTRUE(getOption('hotel.ejecutar_05',TRUE))) hotel_ejecutar_05()
