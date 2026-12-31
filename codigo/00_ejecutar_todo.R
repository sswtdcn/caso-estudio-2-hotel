# Caso 2 - Clasificacion supervisada. Ejecutor integral de reproduccion.
# Desde la raiz del proyecto: source('codigo/00_ejecutar_todo.R', encoding='UTF-8')
# Revision 00.2: cargar espacios de nombres en los procesos que recuperan modelos.
# Cada etapa se ejecuta en Rscript --vanilla, en una copia aislada del proyecto.
# Reanudar tras el fallo conocido de etapa 15 (opcional, desde la raiz):
# options(hotel.reanudar_15=TRUE); source('codigo/00_ejecutar_todo.R', encoding='UTF-8')
# Sin esa opcion, siempre comienza una reproduccion integral nueva.
# No instala paquetes, no modifica datos/codigo/resultados originales y no
# cambia la politica usando el test. Reproduce el protocolo ya congelado.
# Si las decisiones de desarrollo difieren, detiene ANTES de ejecutar el test.
# La repeticion del test es una comprobacion de reproducibilidad, no una
# nueva evaluacion independiente ni una oportunidad de seleccionar modelos.

hotel_ejecutar_todo <- function() {
  v <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call. = FALSE)
  raiz <- normalizePath('.', winslash = '/', mustWork = TRUE)
  proyecto <- 'Proyecto_Hotel_Corregido.Rproj'
  etapas <- c('00_verificar_entorno.R', '01_configuracion.R',
    '02_auditoria_datos.R', '03_particion_temporal.R',
    '04_analisis_exploratorio.R', '05_preprocesamiento_baseline.R',
    '06_regresion_logistica.R', '07_knn.R', '08_svm_lineal.R',
    '09_svm_radial.R', '10_arbol_clasificacion.R', '11_random_forest.R',
    '12_boosting.R', '13_comparacion_modelos.R', '14_calibracion.R',
    '15_politica_operacional.R', '16_test_final.R', '17_interpretacion.R',
    '18_exportar_resultados.R')
  fuentes <- c(proyecto, 'datos/hotel_bookings.csv', file.path('codigo', etapas))
  v(all(file.exists(fuentes)), paste('Faltan archivos:', paste(fuentes[!file.exists(fuentes)], collapse=', ')))
  md5 <- function(p) unname(tools::md5sum(p))
  huellas <- md5(fuentes)
  v(!anyNA(huellas), 'No se pudieron leer todas las fuentes.')
  v(identical(md5('datos/hotel_bookings.csv'), '5bf588c5a949443e021fb7c847d31b27'), 'CSV original modificado.')
  marca <- function(p, s) any(grepl(s, readLines(p, encoding='UTF-8', warn=FALSE), fixed=TRUE))
  v(marca('codigo/06_regresion_logistica.R', 'Revision 06.1'), 'Usar la logistica corregida 06.1.')
  v(marca('codigo/12_boosting.R', 'VERSION CORREGIDA 12.2'), 'Usar Boosting 12.2 con nombre 12_boosting.R.')
  paquetes <- c('glmnet','FNN','LiblineaR','e1071','rpart','ranger','xgboost')
  disponibles <- vapply(paquetes, requireNamespace, logical(1), quietly=TRUE)
  v(all(disponibles), paste('Instalar antes de ejecutar:', paste(paquetes[!disponibles], collapse=', ')))
  versiones <- data.frame(paquete=paquetes, version=vapply(paquetes, function(p) as.character(utils::packageVersion(p)), character(1)))
  rscript <- file.path(R.home('bin'), if (.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
  v(file.exists(rscript), 'No se encontro Rscript de la instalacion actual de R.')
  leer <- function(p) utils::read.csv(p, stringsAsFactors=FALSE, check.names=FALSE, fileEncoding='UTF-8')
  # Si existe una entrega previa, se conserva como referencia de reproduccion.
  # No se copian resultados previos a la copia que ejecutara los modelos.
  tablas <- c('01_validacion_modelos.csv','02_politica_modelos.csv','03_politica_vs_test.csv',
    '04_metricas_test.csv','05_mejora_costos.csv','06_incertidumbre.csv','07_subgrupos.csv',
    '08_capacidad.csv','09_capacidad_diaria.csv','10_importancia.csv','11_particion.csv',
    '12_folds.csv','13_prevalencia_hotel_ajuste.csv','14_prevalencia_mensual_ajuste.csv',
    '15_calibracion_diagnostica.csv','16_calibradores_en_politica.csv',
    '17_sensibilidad_reoptimizada.csv','18_sensibilidad_fija.csv','19_resultados_mensuales.csv')
  ref_rel <- c(file.path('resultados/entrega', tablas), 'resultados/test_final/03_predicciones_test.csv')
  ref <- ref_rel[file.exists(ref_rel)]
  ref_hash <- md5(ref)
  # Avisar si el entorno difiere del registrado. No instalar/actualizar automaticamente.
  rv <- 'resultados/entrega/21_versiones_paquetes.csv'
  if (file.exists(rv)) {
    anterior <- leer(rv); j <- match(versiones$paquete, anterior$paquete)
    distintas <- is.na(j) | versiones$version != anterior$version[j]
    if (any(distintas)) warning(paste('Versiones distintas a la entrega:', paste(versiones$paquete[distintas],collapse=', ')), call.=FALSE)
  }
  padre <- file.path(raiz, 'reproduccion_integral')
  dir.create(padre, showWarnings=FALSE)
  # Reanudacion opcional: reutiliza solo una copia aislada que termino
  # las primeras 15 etapas y fallo en politica, sin haber abierto el test.
  # No copia resultados del proyecto original a la reproduccion.
  reanudar <- isTRUE(getOption('hotel.reanudar_15',FALSE))
  options(hotel.reanudar_15=NULL)
  bitacora <- data.frame(etapa=character(), estado=character(), segundos=numeric(), registro=character())
  primero <- 1L
  if (reanudar) {
    candidatos <- list.dirs(padre,recursive=FALSE,full.names=TRUE)
    apta <- function(d) tryCatch({
      av <- leer(file.path(d,'registros','avance.csv'))
      hs <- leer(file.path(d,'registros','fuentes.csv'))
      vp <- leer(file.path(d,'registros','versiones_paquetes.csv'))
      identical(as.character(av$etapa),etapas[1:16]) &&
        identical(as.character(av$estado),c(rep('OK',15L),'ERROR')) &&
        identical(as.character(hs$archivo),fuentes) &&
        identical(as.character(hs$md5),huellas) &&
        all(file.exists(file.path(d,fuentes))) &&
        identical(md5(file.path(d,fuentes)),huellas) &&
        identical(as.character(vp$paquete),versiones$paquete) &&
        identical(as.character(vp$version),versiones$version) &&
        identical(readLines(file.path(d,'registros','entorno.txt'),n=1L,warn=FALSE), R.version.string) &&
        file.exists(file.path(d,'resultados/calibracion/calibradores.rds')) &&
        file.exists(file.path(d,'registros/15_politica_operacional.log')) &&
        !dir.exists(file.path(d,'resultados/test_final')) &&
        !file.exists(file.path(d,'resultados/politica/sistema_congelado.rds'))
    },error=function(e) FALSE)
    candidatos <- candidatos[vapply(candidatos,apta,logical(1))]
    v(length(candidatos)>0L,'No hay copia compatible para reanudar. No se ha modificado nada. Ejecuta sin la opcion de reanudacion para empezar de cero.')
    # Si hay mas de una copia compatible, usar la de avance mas reciente.
    tiempos <- file.info(file.path(candidatos,'registros','avance.csv'))$mtime
    destino <- candidatos[order(tiempos,decreasing=TRUE)[1L]]
    destino <- normalizePath(destino,winslash='/',mustWork=TRUE)
    registros <- file.path(destino,'registros')
    # Preservar el registro fallido y la bitacora original antes de reanudar.
    respaldo <- tempfile(pattern='intento_anterior_',tmpdir=registros)
    v(dir.create(respaldo),'No se pudo respaldar el intento anterior.')
    guardar <- c('avance.csv','15_politica_operacional.log','estado_final.txt')
    guardar <- guardar[file.exists(file.path(registros,guardar))]
    v(all(file.copy(file.path(registros,guardar),respaldo,overwrite=FALSE)), 'No se pudo conservar la bitacora fallida.')
    bitacora <- leer(file.path(registros,'avance.csv'))[1:15,,drop=FALSE]
    primero <- 16L
    cat('[OK] Reanudacion: 15 etapas previas verificadas por bitacora, fuentes y versiones.\n')
    cat('Se conserva el intento fallido en:',respaldo,'\n')
  } else {
    destino <- tempfile(pattern='ejecucion_', tmpdir=padre)
    v(dir.create(destino), 'No se pudo crear la copia aislada.')
    destino <- normalizePath(destino, winslash='/', mustWork=TRUE)
    for (d in c('codigo','datos','resultados','figuras','registros')) v(dir.create(file.path(destino,d)), paste('No se pudo crear',d))
    v(all(file.copy(file.path(raiz,fuentes), file.path(destino,fuentes), overwrite=FALSE)), 'Error copiando las fuentes.')
    v(identical(md5(file.path(destino,fuentes)),huellas), 'La copia no coincide con las fuentes.')
    registros <- file.path(destino,'registros')
    utils::write.csv(data.frame(archivo=fuentes,md5=huellas), file.path(registros,'fuentes.csv'),row.names=FALSE)
    utils::write.csv(versiones,file.path(registros,'versiones_paquetes.csv'),row.names=FALSE)
    writeLines(c(R.version.string, capture.output(utils::sessionInfo())),file.path(registros,'entorno.txt'))
  }
  # Los procesos Rscript son independientes: los namespaces del padre y de
  # etapa 14 no se heredan. Cargar las dependencias ANTES de deserializar
  # modelos en 15 y 16. No editar scripts que forman parte de las huellas.
  lanzador <- file.path(registros,'ejecutar_prediccion.R')
  writeLines(c(
    "args <- commandArgs(trailingOnly=TRUE)",
    "stopifnot(length(args)==1L)",
    "paquetes <- c('glmnet','FNN','LiblineaR','e1071','rpart','ranger','xgboost')",
    "ok <- vapply(paquetes, requireNamespace, logical(1), quietly=TRUE)",
    "if(!all(ok)) stop(paste('Faltan paquetes:',paste(paquetes[!ok],collapse=', ')))",
    "if(is.null(utils::getS3method('predict','LiblineaR',optional=TRUE))) stop('No se registro predict.LiblineaR.')",
    "cat('[OK] Dependencias de prediccion cargadas en el proceso limpio.\\n')",
    "source(args[1L],local=globalenv(),encoding='UTF-8')"
  ),lanzador,useBytes=TRUE)
  utils::write.csv(data.frame(archivo=c('codigo/00_ejecutar_todo.R','registros/ejecutar_prediccion.R'),
    md5=c(md5(file.path(raiz,'codigo/00_ejecutar_todo.R')),md5(lanzador))),
    file.path(registros,'ejecutor_version_00_2.csv'),row.names=FALSE)
  ruta_bitacora <- file.path(registros,'avance.csv')
  estado <- 'INCOMPLETO: revisar avance.csv y registros de etapa.'
  on.exit({ setwd(raiz); writeLines(estado,file.path(registros,'estado_final.txt')) },add=TRUE)
  # Los hijos usan las bibliotecas de la sesion actual, aun con --vanilla.
  libs_prev <- Sys.getenv('R_LIBS',unset=NA_character_)
  on.exit({if(is.na(libs_prev)) Sys.unsetenv('R_LIBS') else Sys.setenv(R_LIBS=libs_prev)},add=TRUE)
  Sys.setenv(R_LIBS=paste(.libPaths(),collapse=.Platform$path.sep))
  setwd(destino)
  cat('REPRODUCCION INTEGRAL - VERSION 00.2 - copia aislada\n', destino, '\n', sep='')
  cat('Las salidas originales no se sobrescriben.\n'); flush.console()
  # Valores aprobados EN DESARROLLO; nunca se usan las etiquetas del test
  # para esta puerta de control. Si cambia el ganador, no se fuerza KNN.
  revisar_congelado <- function() {
    f <- readRDS('resultados/politica/sistema_congelado.rds'); s <- f$sistema; b <- f$baseline
    igual <- function(x,y) isTRUE(all.equal(x,y,tolerance=1e-10,check.attributes=FALSE))
    v(identical(s$modelo,'KNN') && identical(s$variante,'original') &&
      identical(s$regla,'umbral_con_cupo') && igual(s$umbral,.2) && igual(s$capacidad,.1) &&
      igual(s$c_fp,1) && igual(s$c_fn,10) && igual(s$semilla,2026) &&
      identical(b$modelo,'Baseline') && identical(b$regla,'sin_intervencion') &&
      is.infinite(b$umbral) && b$umbral>0, 'Politica de desarrollo distinta. No abrir test.')
    m <- readRDS(s$ruta_modelo)
    v(identical(m$configuracion,'KNN_201_suavizada') && igual(m$k,201) &&
      identical(m$variante,'suavizada') && igual(m$fuerza,10), 'Configuracion KNN distinta. No abrir test.')
    p <- f$resultados_politica; a <- p[p$rol=='sistema',]; z <- p[p$rol=='baseline',]
    v(nrow(a)==1L && nrow(z)==1L && igual(a$costo,1443) && igual(z$costo,1520) &&
      igual(a$acciones,33) && igual(a$tp,10) && igual(a$fp,23) && igual(a$fn,142),
      'Resultados de politica distintos de los aprobados. No abrir test.')
    # Comparar decisiones con el archivo original si esta presente, sin usar test.
    orig <- file.path(raiz,'resultados/politica/sistema_congelado.rds')
    if(file.exists(orig)) {
      g <- readRDS(orig)
      campos <- c('modelo','variante','regla','umbral','capacidad','c_fp','c_fn','semilla','calibrador')
      v(igual(s[campos],g$sistema[campos]) && igual(b[campos],g$baseline[campos]),
        'No coincide el sistema congelado original. No abrir test.')
    }
    cat('[OK] Decisiones y costo de desarrollo reproducidos antes del test.\n')
  }
  for (i in seq.int(primero,length(etapas))) {
    s <- etapas[i]
    if (identical(s,'16_test_final.R')) revisar_congelado()
    ruta <- file.path('codigo',s); log <- file.path(registros,paste0(sub('\\.R$','',s),'.log'))
    cat(sprintf('\n[%02d/%02d] %s\n',i,length(etapas),s)); flush.console()
    inicio <- proc.time()[['elapsed']]
    # stdout y stderr van al mismo archivo; codigo de retorno distinto de cero detiene la cadena.
    args <- if (s %in% c('15_politica_operacional.R','16_test_final.R')) {
      c('--vanilla',shQuote('registros/ejecutar_prediccion.R'),shQuote(ruta))
    } else c('--vanilla',shQuote(ruta))
    codigo <- system2(rscript,args=args,stdout=log,stderr=log,wait=TRUE)
    segundos <- proc.time()[['elapsed']]-inicio
    ok <- isTRUE(codigo==0L)
    bitacora <- rbind(bitacora,data.frame(etapa=s,estado=if(ok)'OK' else 'ERROR',segundos=segundos,registro=basename(log)))
    utils::write.csv(bitacora,ruta_bitacora,row.names=FALSE)
    if(file.exists(log)) cat(paste(tail(readLines(log,warn=FALSE),if(ok) 6L else 25L),collapse='\n'),'\n')
    v(ok,paste('Fallo en',s,'; revisar',log,'. No se ejecutan etapas siguientes.'))
    cat(sprintf('[OK] %s (%.1f s)\n',s,segundos)); flush.console()
  }
  # Comprobaciones posteriores a la repeticion del protocolo. No hay ajuste
  # ni seleccion posterior a este punto. Valores de referencia ya publicados.
  ent <- 'resultados/entrega'; fig <- 'figuras/entrega'
  v(all(file.exists(file.path(ent,tablas))) && length(list.files(ent,pattern='^[0-9]{2}_'))==23L &&
    length(list.files(fig,pattern='\\.png$'))==14L,'Entrega regenerada incompleta.')
  t <- leer(file.path(ent,'04_metricas_test.csv')); a <- t[t$rol=='sistema',]; b <- t[t$rol=='baseline',]
  esperado <- c(n=15843,positivos=284,acciones=22,tp=1,fp=21,fn=283,tn=15538,costo=2851)
  v(nrow(a)==1L && nrow(b)==1L && all(names(esperado)%in%names(a)) &&
    all(unlist(a[names(esperado)],use.names=FALSE)==esperado) && b$costo==2840 && b$acciones==0,
    'Test no reproduce los conteos/costos aprobados. No modificar el sistema.')
  z <- leer(file.path(ent,'01_validacion_modelos.csv'))
  v(nrow(z)==9L && all(z$n_oof==26066) && abs(z$log_loss[z$modelo=='Logistica Ridge']-.1265487)<1e-6 &&
    abs(a$roc_auc-.578361)<1e-6 && abs(a$pr_auc-.0263892)<1e-6 && abs(a$log_loss-.0929622)<1e-6,
    'Metricas principales distintas de las aprobadas.')
  # Comparar valores y esquema de CSV, no los hashes de salidas generadas:
  # timestamps, compresion y representacion grafica pueden variar por plataforma.
  comparar <- function(p) {
    x <- leer(file.path(raiz,p)); y <- leer(p)
    if(!identical(names(x),names(y)) || nrow(x)!=nrow(y)) return(FALSE)
    all(vapply(names(x),function(k) {
      a <- x[[k]]; b <- y[[k]]
      if(is.numeric(a)&&is.numeric(b)) {
        if(!identical(is.na(a),is.na(b))) return(FALSE)
        return(isTRUE(all.equal(a,b,tolerance=1e-7,scale=1,check.attributes=FALSE)))
      }
      identical(as.character(a),as.character(b))
    },logical(1)))
  }
  if(length(ref)) {
    v(identical(md5(file.path(raiz,ref)),ref_hash),'La referencia original cambio durante la reproduccion.')
    coincide <- vapply(ref,comparar,logical(1))
    utils::write.csv(data.frame(archivo=ref,coincide=coincide),file.path(registros,'comparacion_referencia.csv'),row.names=FALSE)
    v(all(coincide),paste('Diferencias con la entrega anterior:',paste(ref[!coincide],collapse=', '),'. Revisar; no cambiar el modelo.'))
  }
  v(identical(md5(file.path(raiz,fuentes)),huellas),'Una fuente original cambio durante la ejecucion.')
  estado <- paste('COMPLETADO. 19 etapas; controles principales superados.',
    'Referencias CSV comparadas:',length(ref),'de',length(ref_rel),'.',
    if(reanudar)'Modo: reanudacion desde etapa 15.' else 'Modo: desde cero.')
  if(reanudar) cat('\n[OK] 19 etapas verificadas en sesiones limpias (15 previas + 4 reanudadas).\n')
  else cat('\n[OK] 19 etapas ejecutadas en sesiones limpias.\n')
  cat('[OK] Test reproducido: 15843 reservas | costo sistema 2851 | baseline 2840.\n')
  cat('[OK] 23 archivos de evidencia | 14 figuras.\n')
  cat('[OK] CSV de referencia coincidentes:',length(ref),'de',length(ref_rel),'\n')
  if(length(ref)<length(ref_rel)) cat('AVISO: comparacion con entrega previa parcial o no disponible. Controles principales verificados.\n')
  cat('REPRODUCCION INTEGRAL COMPLETADA. Originales conservados.\n')
  cat('Copia y registros:',destino,'\n')
  invisible(destino)
}

hotel_ejecutar_todo()
