# Caso 2 - Clasificacion supervisada de cancelaciones tardias e inasistencias.
# Etapa 18: consolidar evidencia ya generada para informe y presentacion.
# R base. No entrena, no predice, no selecciona ni modifica el test.
# Ejecutar desde la raiz del proyecto RStudio.
hotel_ejecutar_18 <- function() {
  v <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
  eq <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-8,check.attributes=FALSE))
  v(file.exists('Proyecto_Hotel_Corregido.Rproj'),'Abre el proyecto .Rproj antes de ejecutar.')
  leer <- function(p) {
    v(file.exists(p),paste('Falta archivo:',p))
    utils::read.csv(p,stringsAsFactors=FALSE,fileEncoding='UTF-8',check.names=FALSE)
  }
  hash <- function(p) unname(tools::md5sum(p))
  rf <- 'resultados/politica/sistema_congelado.rds'
  v(file.exists(rf),'Falta sistema congelado de etapa 15.')
  f <- readRDS(rf)
  v(identical(f$version,'15.1')&&identical(f$sistema$modelo,'KNN')&&
    identical(f$sistema$variante,'original')&&eq(f$sistema$umbral,.2)&&
    eq(f$sistema$capacidad,.1)&&f$sistema$c_fp==1&&f$sistema$c_fn==10,
    'Sistema distinto del aprobado. No seleccionar usando test.')
  v(all(file.exists(names(f$huellas)))&&identical(hash(names(f$huellas)),unname(f$huellas)),
    'Una fuente del sistema congelado ha cambiado.')
  rutas_integridad <- c('resultados/comparacion/11_integridad_fuentes.csv',
    'resultados/calibracion/06_integridad_fuentes.csv','resultados/politica/16_integridad_fuentes.csv',
    'resultados/test_final/10_integridad_fuentes.csv','resultados/interpretacion/10_integridad_fuentes.csv')
  for(p in rutas_integridad) {
    h <- leer(p)
    v(all(c('archivo','md5')%in%names(h))&&all(file.exists(h$archivo))&&
      identical(hash(h$archivo),as.character(h$md5)),paste('Integridad no coincide:',p))
  }
  v(file.exists('datos/hotel_bookings.csv')&&identical(hash('datos/hotel_bookings.csv'),unname(f$md5_csv)),
    'El CSV original no coincide con la huella congelada.')
  cat('[OK] Sistema congelado y fuentes de etapas 13 a 17 verificados.\n')
  # Tabla de validacion: todas las metricas proceden de OOF comunes.
  # Costos ilustrativos al umbral 0.5, sin cupo; no son los costos de politica.
  met <- leer('resultados/comparacion/01_metricas_folds.csv')
  pond <- leer('resultados/politica/01_ponderado_metricas_folds.csv')
  pm <- readRDS('resultados/politica/modelo_logistica_ponderada.rds')
  pond <- pond[pond$configuracion==pm$configuracion,,drop=FALSE]
  campos <- c('fold','configuracion','n','positivos','roc_auc','pr_auc','log_loss','brier','precision','recall','f1','tp','fp','fn','tn')
  v(all(campos%in%names(met))&&all(campos%in%names(pond)),'Columnas de validacion incompatibles.')
  pond$modelo <- 'Logistica Ridge ponderada'
  met <- rbind(met[,c('modelo',campos)],pond[,c('modelo',campos)])
  modelos <- unique(met$modelo)
  v(length(modelos)==9L&&nrow(met)==36L,'Se esperaban 9 candidatos y 36 filas de validacion.')
  base <- met[met$modelo=='Baseline',]; base <- base[order(base$fold),]
  v(sum(base$n)==26066L&&sum(base$positivos)==736L,'Totales OOF incompatibles.')
  media <- function(x) if(all(is.na(x))) NA_real_ else mean(x,na.rm=TRUE)
  tabla <- do.call(rbind,lapply(modelos,function(m) {
    a <- met[met$modelo==m,]; a <- a[order(a$fold),]
    v(nrow(a)==4L&&identical(as.character(a$fold),as.character(base$fold))&&
      eq(a$n,base$n)&&eq(a$positivos,base$positivos)&&
      all(a$tp+a$fp+a$fn+a$tn==a$n)&&all(a$tp+a$fn==a$positivos),paste('Folds incompatibles:',m))
    d <- base$log_loss-a$log_loss
    data.frame(modelo=m,configuracion=a$configuracion[1],n_oof=sum(a$n),
      roc_auc=mean(a$roc_auc),roc_auc_sd=stats::sd(a$roc_auc),pr_auc=mean(a$pr_auc),
      pr_auc_sd=stats::sd(a$pr_auc),log_loss=mean(a$log_loss),log_loss_sd=stats::sd(a$log_loss),
      brier=mean(a$brier),precision=media(a$precision),precision_folds_validos=sum(!is.na(a$precision)),
      recall=mean(a$recall),f1=mean(a$f1),umbral=.5,costo_total_oof=sum(a$fp+10*a$fn),
      mejora_log_loss=mean(d),mejora_log_loss_sd=stats::sd(d),folds_mejora=sum(d>1e-12),
      stringsAsFactors=FALSE)
  }))
  tabla <- tabla[order(tabla$log_loss,-tabla$pr_auc),]
  # La tabla operacional corresponde a OTRO bloque, no mezclar con OOF.
  pol <- leer('resultados/politica/10_comparacion_escenario_principal.csv')
  v(nrow(pol)==9L&&setequal(pol$modelo,modelos)&&all(pol$n==4717L)&&all(pol$positivos==152L)&&
    all(pol$c_fp==1&pol$c_fn==10&pol$capacidad==.1)&&all(pol$costo==pol$fp+10*pol$fn),
    'Tabla operacional incompatible.')
  sel <- leer('resultados/politica/13_sistema_seleccionado.csv')
  mt <- leer('resultados/test_final/01_metricas_test.csv')
  dif <- leer('resultados/test_final/02_comparacion_vs_baseline.csv')
  per <- leer('resultados/interpretacion/01_comparacion_politica_test.csv')
  mejora <- leer('resultados/interpretacion/02_mejora_costos.csv')
  inc <- leer('resultados/test_final/08_incertidumbre_costos.csv')
  sg <- leer('resultados/test_final/05_subgrupos_hotel.csv')
  uso <- leer('resultados/interpretacion/05_utilizacion_cupos.csv')
  imp <- leer('resultados/interpretacion/07_importancia_permutacion.csv')
  diario <- leer('resultados/test_final/04_control_capacidad_diaria.csv')
  pt <- leer('resultados/test_final/03_predicciones_test.csv')
  for(rol in c('sistema','baseline')) {
    a <- mt[mt$rol==rol,]; b <- per[per$rol==rol&per$bloque=='test',];
    c0 <- per[per$rol==rol&per$bloque=='politica',]; s <- sel[sel$rol==rol,]
    v(nrow(a)==1L&&nrow(b)==1L&&nrow(c0)==1L&&nrow(s)==1L&&
      a$n==15843L&&a$positivos==284L&&c0$n==4717L&&c0$positivos==152L,
      paste('Periodos incompatibles:',rol))
    for(k in c('tp','fp','fn','tn','costo','acciones')) {
      v(eq(a[[k]],b[[k]])&&eq(s[[k]],c0[[k]]),paste('Resultados no reconciliados:',rol,k))
    }
    v(a$costo==a$fp+10*a$fn&&a$tp+a$fp+a$fn+a$tn==a$n,
      paste('Costo o matriz invalida:',rol))
  }
  a <- mt[mt$rol=='sistema',]; b <- mt[mt$rol=='baseline',]
  v(eq(dif$mejora_costo,b$costo-a$costo)&&eq(dif$reduccion_pct,100*(b$costo-a$costo)/b$costo),
    'Diferencia de costos incompatible.')
  v(nrow(imp)==12L&&all(imp$repeticiones==2L),'Importancia incompleta.')
  # Verificar si el cupo fue vinculante usando predicciones YA guardadas.
  # Baja utilizacion global no basta para afirmar ausencia de saturacion local.
  p <- pt[pt$rol=='sistema',,drop=FALSE]; d <- diario[diario$rol=='sistema',,drop=FALSE]
  v(nrow(p)==15843L&&!anyDuplicated(p$id_fila)&&nrow(d)==152L&&all(d$acciones<=d$cupo),
    'Predicciones/cupos test incompatibles.')
  dias <- do.call(rbind,lapply(split(p,as.character(p$fecha_corte)),function(x) {
    cupo <- unique(x$cupo_diario); eleg <- sum(x$probabilidad>=f$sistema$umbral); ac <- sum(x$accion)
    v(length(cupo)==1L&&ac==min(eleg,cupo),'La regla fija no coincide con acciones exportadas.')
    data.frame(fecha_corte=x$fecha_corte[1],n=nrow(x),cupo=cupo,superan_umbral=eleg,
      acciones=ac,omitidas_por_cupo=eleg-ac,cupo_agotado=cupo>0&&ac==cupo)
  }))
  j <- match(dias$fecha_corte,d$fecha_corte)
  v(!anyNA(j)&&eq(dias$acciones,d$acciones[j])&&eq(dias$cupo,d$cupo[j]),'Capacidad diaria no reconciliada.')
  cap <- data.frame(dias=nrow(dias),cupos=sum(dias$cupo),acciones=sum(dias$acciones),
    dias_con_acciones=sum(dias$acciones>0),dias_cupo_agotado=sum(dias$cupo_agotado),
    dias_restringidos_por_cupo=sum(dias$omitidas_por_cupo>0),omitidas_por_cupo=sum(dias$omitidas_por_cupo),
    utilizacion=sum(dias$acciones)/sum(dias$cupo))
  v(eq(cap$acciones,a$acciones),'Acciones de capacidad incompatibles.')
  # Seleccion de evidencia para el informe. Copias sin modificar originales.
  sal <- 'resultados/entrega'; fig <- 'figuras/entrega'
  dir.create(sal,recursive=TRUE,showWarnings=FALSE); dir.create(fig,recursive=TRUE,showWarnings=FALSE)
  exp <- function(x,n) utils::write.csv(x,file.path(sal,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
  exp(tabla,'01_validacion_modelos.csv'); exp(pol,'02_politica_modelos.csv'); exp(per,'03_politica_vs_test.csv')
  exp(mt,'04_metricas_test.csv'); exp(mejora,'05_mejora_costos.csv'); exp(inc,'06_incertidumbre.csv')
  exp(sg,'07_subgrupos.csv'); exp(cap,'08_capacidad.csv'); exp(dias,'09_capacidad_diaria.csv'); exp(imp,'10_importancia.csv')
  fuentes <- c('resultados/particion/01_resumen_particion.csv','resultados/particion/02_folds_temporales.csv',
    'resultados/eda/02_prevalencia_hotel.csv','resultados/eda/03_prevalencia_mensual.csv',
    'resultados/calibracion/01_metricas_calibracion.csv','resultados/politica/05_metricas_variantes_politica.csv',
    'resultados/politica/11_sensibilidad_reoptimizada.csv','resultados/politica/12_sensibilidad_sistema_fijo.csv',
    'resultados/interpretacion/03_resultados_mensuales.csv')
  dest <- c('11_particion.csv','12_folds.csv','13_prevalencia_hotel_ajuste.csv','14_prevalencia_mensual_ajuste.csv',
    '15_calibracion_diagnostica.csv','16_calibradores_en_politica.csv','17_sensibilidad_reoptimizada.csv',
    '18_sensibilidad_fija.csv','19_resultados_mensuales.csv')
  graficos <- c('figuras/eda/01_distribucion_clases.png','figuras/eda/02_prevalencia_hotel.png',
    'figuras/eda/03_prevalencia_mensual.png','figuras/comparacion/01_curvas_roc_folds.png',
    'figuras/comparacion/02_curvas_pr_folds.png','figuras/comparacion/03_metricas_media_sd.png',
    'figuras/calibracion/01_curvas_calibracion.png','figuras/politica/01_costo_modelos.png',
    'figuras/politica/02_calibracion_politica.png','figuras/test_final/01_curvas_roc_pr_test.png',
    'figuras/test_final/02_calibracion_test.png','figuras/interpretacion/01_generalizacion_costo.png',
    'figuras/interpretacion/02_deriva_prevalencia.png','figuras/interpretacion/03_importancia_permutacion.png')
  gdest <- file.path(fig,paste0(sprintf('%02d_',seq_along(graficos)),basename(graficos)))
  origen <- c(fuentes,graficos); destino <- c(file.path(sal,dest),gdest)
  v(all(file.exists(origen)),paste('Faltan fuentes:',paste(origen[!file.exists(origen)],collapse=', ')))
  v(all(file.copy(origen,destino,overwrite=TRUE))&&identical(hash(origen),hash(destino)), 'Error copiando evidencia.')
  exp(data.frame(origen=origen,destino=destino,md5=hash(origen)),'20_indice_copias.csv')
  paquetes <- c('glmnet','FNN','LiblineaR','e1071','rpart','ranger','xgboost')
  versiones <- data.frame(paquete=paquetes,version=vapply(paquetes,function(z) if(requireNamespace(z,quietly=TRUE))as.character(utils::packageVersion(z))else NA_character_,character(1)))
  v(!anyNA(versiones$version),'Faltan paquetes usados por el proyecto.')
  exp(versiones,'21_versiones_paquetes.csv')
  writeLines(c('ETAPA 18 - EVIDENCIA PARA ENTREGA',
    '01: validacion temporal OOF; medias no ponderadas de 4 folds. SD descriptiva. PR-AUC = average precision.',
    'Precision media solo en folds con predicciones positivas; NA significa indefinida, no cero.',
    'Costo OOF diagnostico: suma de FP + 10*FN, umbral 0.5 sin cupo. No comparar directamente con el costo de otro periodo.',
    '02: bloque de politica, seleccion de variante y regla por costo; resultados de seleccion, no test independiente.',
    '03 a 07: comparacion politica-test, resultados congelados, incertidumbre bootstrap descriptiva y subgrupos.',
    '08 y 09: uso y restricciones de cupo obtenidos de decisiones guardadas; sin nuevas predicciones.',
    '10: importancia exploratoria en politica, no causalidad, dos permutaciones por variable.',
    '15: calibradores diagnosticados en su ajuste; 16: evaluacion en politica; 17 y 18: sensibilidad previa al test.',
    'Costos relativos supuestos; no son ahorro monetario ni efecto causal de intervenir.',
    'No implementar automaticamente KNN bajo escenario principal si el costo test supera el baseline.',
    'No se reentrena ni se cambia el sistema; no se selecciona ninguna alternativa usando test.',
    'Versiones corresponden al entorno de exportacion; registros anteriores documentan las sesiones de entrenamiento.',
    paste('Semilla:',f$semilla),paste('MD5 sistema:',hash(rf)), '',capture.output(utils::sessionInfo())),file.path(sal,'22_registro_exportacion.txt'))
  # Inventario de evidencia y archivos fundamentales para el futuro ejecutor.
  archivos <- unique(c(list.files(sal,full.names=TRUE,pattern='^[0-9]{2}_'),gdest,
    rf,'resultados/particion/manifiesto_test.rds',names(f$huellas),rutas_integridad,
    'resultados/test_final/03_predicciones_test.csv','resultados/interpretacion/01_comparacion_politica_test.csv',
    'codigo/18_exportar_resultados.R'))
  archivos <- setdiff(archivos,file.path(sal,'23_manifiesto_entrega.csv'))
  v(all(file.exists(archivos)),'Faltan archivos del manifiesto.')
  exp(data.frame(archivo=archivos,bytes=file.info(archivos)$size,md5=hash(archivos)),'23_manifiesto_entrega.csv')
  v(identical(hash(names(f$huellas)),unname(f$huellas)),'Fuente congelada modificada durante exportacion.')
  print(tabla[,c('modelo','roc_auc','pr_auc','log_loss','costo_total_oof','folds_mejora')],row.names=FALSE)
  print(mejora,row.names=FALSE); print(cap,row.names=FALSE)
  cat('[OK] 9 candidatos | 4 folds | 26066 OOF por candidato.\n')
  cat('[OK] 23 archivos de evidencia en resultados/entrega | 14 figuras en figuras/entrega.\n')
  cat('EXPORTACION COMPLETADA. Sistema y test sin cambios. Pendiente ejecucion integral.\n')
  invisible(NULL)
}
if(isTRUE(getOption('hotel.ejecutar_18',TRUE))) hotel_ejecutar_18()
