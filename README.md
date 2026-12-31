# Proyecto Integrador — Caso 2: Clasificación Supervisada

**Predicción de cancelaciones tardías de reservas hoteleras e inasistencias**  
Estadística Aplicada · Departamento de Ingeniería Industrial · Universidad de Santiago de Chile  
Grupo 9 · Semestre 2026-2

## 1. Objetivo y alcance

El proyecto evalúa si es posible priorizar reservas con riesgo de cancelación tardía o inasistencia para apoyar las confirmaciones preventivas del área de Reservas y Revenue Management. La unidad de análisis es una reserva. La clase positiva corresponde a cancelación o inasistencia (`is_canceled = 1`). El instante de predicción se define como el cierre del día anterior a la llegada prevista.

Se utiliza el dataset Hotel Booking Demand. La base contiene 119.390 registros y 32 variables; la regla retrospectiva de elegibilidad deja 70.908 reservas. Se emplean 12 predictores candidatos. La fuente, licencia, diccionario, criterios de inclusión y limitaciones de disponibilidad temporal se detallan en `DATASET_README.md`.

El análisis compara modelos de clasificación mediante validación temporal, evalúa su calibración y selecciona una política de priorización considerando costos relativos y capacidad diaria. El test se utiliza únicamente para evaluar el sistema seleccionado y congelado. La intervención es simulada: no se estima el efecto causal de contactar a los huéspedes.

## 2. Requisitos y preparación

- R y RStudio instalados. Entorno verificado por el equipo: R 4.6.1, Windows de 64 bits.
- Paquetes de modelamiento: `glmnet`, `FNN`, `LiblineaR`, `e1071`, `rpart`, `ranger` y `xgboost`.
- Las versiones utilizadas se registran en `resultados/entrega/21_versiones_paquetes.csv` y en los registros de sesión. Para reproducir los resultados se recomienda utilizar las mismas versiones de R y de los paquetes. No se garantiza equivalencia numérica entre plataformas o versiones distintas.
- Permisos de lectura y escritura en la carpeta del proyecto, y espacio suficiente para una copia aislada, los modelos y sus salidas.
- No se requiere instalar Git ni LaTeX para ejecutar el análisis en R. La compilación de un informe R Markdown, si se incluye, tiene requisitos independientes.

Instalar únicamente los paquetes faltantes desde la consola de RStudio. Este paso requiere conexión a Internet; el análisis posterior utiliza el CSV local.

```r
paquetes <- c("glmnet", "FNN", "LiblineaR", "e1071", "rpart", "ranger", "xgboost")
faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes) > 0L) {
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}
stopifnot(all(vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)))
```

Si el registro de versiones de la entrega está disponible, consultar las diferencias antes de ejecutar:

```r
ruta_versiones <- "resultados/entrega/21_versiones_paquetes.csv"
if (file.exists(ruta_versiones)) {
  versiones <- read.csv(ruta_versiones, stringsAsFactors = FALSE)
  versiones$version_local <- vapply(versiones$paquete, function(p) {
    if (requireNamespace(p, quietly = TRUE)) {
      as.character(utils::packageVersion(p))
    } else NA_character_
  }, character(1))
  print(versiones)
}
```

El ejecutor no instala ni actualiza paquetes automáticamente. Si falta alguno o se produce una incompatibilidad, revisar los registros y resolverla antes de continuar; no modificar los criterios de selección o los resultados esperados para forzar una comprobación.

## 3. Ejecución integral desde una sesión limpia

1. Extraer completamente la carpeta de entrega en una ubicación local con permisos de escritura. No ejecutar dentro de la vista de un archivo ZIP.
2. Abrir `Proyecto_Hotel_Corregido.Rproj` en RStudio. Conservar los nombres internos y la estructura de carpetas.
3. Reiniciar la sesión de R (Session > Restart R; `Ctrl + Shift + F10` en Windows). No restaurar un espacio de trabajo anterior.
4. Comprobar que `getwd()` corresponde a la raíz del proyecto y que los archivos requeridos existen:

```r
getwd()
stopifnot(file.exists("Proyecto_Hotel_Corregido.Rproj"),
          file.exists("datos/hotel_bookings.csv"),
          file.exists("codigo/00_ejecutar_todo.R"))
```

5. Ejecutar desde la consola:

```r
options(hotel.reanudar_15 = FALSE)
source("codigo/00_ejecutar_todo.R", encoding = "UTF-8")
```

El ejecutor versión 00.2 realiza las 19 etapas en procesos independientes `Rscript --vanilla`, dentro de una nueva copia aislada. Carga explícitamente las dependencias de predicción en las etapas que lo requieren. Registra el avance y detiene el flujo ante errores o discrepancias en los controles. La semilla base del proyecto es 2026. Se conservan las versiones corregidas 06.1 (logística) y 12.2 (XGBoost), con sus nombres canónicos `06_regresion_logistica.R` y `12_boosting.R`.

La ejecución incluye todos los entrenamientos y las búsquedas de hiperparámetros; su duración depende del equipo. No se requiere intervención manual entre etapas. No ejecutar los scripts individuales en paralelo con el ejecutor. No se necesita reanudar una ejecución anterior para reproducir el proyecto.

## 4. Estructura y orden del análisis

Los 19 scripts de análisis se invocan en el siguiente orden. El archivo `00_ejecutar_todo.R` es el coordinador y no se cuenta como una etapa adicional del análisis.

| Script en `codigo/` | Función |
|---|---|
| `00_verificar_entorno.R` | Verificación del CSV, carpetas y entorno. |
| `01_configuracion.R` | Configuración, rutas relativas y semilla. |
| `02_auditoria_datos.R` | Calidad de datos, elegibilidad y disponibilidad temporal. |
| `03_particion_temporal.R` | Separación cronológica, maduración de etiquetas y folds. |
| `04_analisis_exploratorio.R` | EDA restringido al bloque de ajuste. |
| `05_preprocesamiento_baseline.R` | Transformaciones dentro de folds y baseline probabilístico. |
| `06_regresion_logistica.R` | Logística clásica y Ridge. |
| `07_knn.R` | KNN tradicional y suavizado. |
| `08_svm_lineal.R` | SVM lineal y transformación probabilística temporal. |
| `09_svm_radial.R` | SVM con kernel radial. |
| `10_arbol_clasificacion.R` | Árbol CART. |
| `11_random_forest.R` | Random Forest probabilístico. |
| `12_boosting.R` | XGBoost. |
| `13_comparacion_modelos.R` | Métricas comunes, curvas y diferencias por fold. |
| `14_calibracion.R` | Calibradores ajustados en el bloque independiente. |
| `15_politica_operacional.R` | Ridge ponderado, costos, capacidad y congelación del sistema. |
| `16_test_final.R` | Evaluación final del sistema y baseline sin reajuste. |
| `17_interpretacion.R` | Generalización, cobertura e importancia exploratoria. |
| `18_exportar_resultados.R` | Consolidación de tablas, gráficos y manifiesto. |

Otros componentes:

- `datos/hotel_bookings.csv`: copia inalterada del CSV utilizado.
- `DATASET_README.md`: procedencia y diccionario de variables.
- `propuesta_problema_completa.pdf`: propuesta del proyecto.
- `resultados/`: resultados por etapa, modelos y evidencia consolidada.
- `figuras/`: gráficos estadísticos generados por los scripts.
- `reproduccion_integral/`: copias aisladas creadas durante las pruebas.

La presentación y el informe de respaldo se distribuyen como documentos de entrega, separados del código. El informe no sustituye los scripts ni contiene volcados de consola.

## 5. Integridad del dataset

| Control | Valor |
|---|---|
| Archivo | `datos/hotel_bookings.csv` |
| Tamaño | 16.855.599 bytes |
| Filas de datos | 119.390 |
| Columnas | 32 |
| MD5 | `5bf588c5a949443e021fb7c847d31b27` |
| SHA-256 | `7c2ae42a7353905ea136e5c2287f17c92c5435826598bfbb8491c6f0c7b1fc06` |

El ejecutor y la verificación del entorno comprueban el MD5. No editar el CSV, cambiar su codificación ni guardarlo nuevamente mediante Excel. Consultar `DATASET_README.md` para los detalles de licencia y fuente.

## 6. Protocolo estadístico y prevención de fuga

| Conjunto | Reservas | Uso |
|---|---:|---|
| Ajuste | 38.250 | Cuatro folds temporales expansivos y ajuste final. |
| Calibración | 6.186 | Ajuste de calibradores externos. |
| Política | 4.717 | Comparación de variantes, costos y capacidad. |
| Desarrollo no utilizado | 5.912 | Separaciones y restricciones temporales de maduración. |
| Test | 15.843 | Evaluación final congelada. |
| Total elegible | 70.908 | |

Las transformaciones se aprenden dentro de cada entrenamiento. Las etiquetas deben haber madurado antes de su uso. El tratamiento del desbalance mediante pesos de clase se estudia únicamente dentro de los entrenamientos. Las comparaciones iniciales usan las mismas 26.066 predicciones fuera del entrenamiento por candidato (736 positivos), con cuatro folds comunes. PR-AUC se calcula mediante la convención de average precision. Los promedios de validación se calculan por fold, mientras que los costos diagnósticos OOF se suman al umbral 0,5 sin cupo. No confundirlos con los costos de política o test.

El ejecutor verifica que se reproduzcan las decisiones de desarrollo antes de iniciar la etapa de test. Si no coinciden, se detiene; no fuerza la selección de un modelo diferente. La repetición de la evaluación del test es una comprobación de reproducibilidad del protocolo original, no una segunda evaluación independiente ni una oportunidad de ajustar el modelo.

## 7. Resultados de referencia verificados

En validación temporal, Ridge obtuvo ROC-AUC 0,637749 y Log-loss 0,126549; el baseline obtuvo 0,500000 y 0,131451, respectivamente. Ridge y XGBoost mejoraron el Log-loss de la referencia en los cuatro folds; Ridge ponderado también lo hizo, sin superar el promedio de Ridge no ponderado.

La selección operacional fue KNN con 201 vecinos, suavizado de probabilidades (fuerza 10), sin recalibración externa, umbral 0,20 y capacidad máxima diaria del 10 %. El escenario principal considera costos relativos de 1 por falso positivo y 10 por falso negativo.

| Indicador | Bloque de política | Test final |
|---|---:|---:|
| Reservas | 4.717 | 15.843 |
| Positivos | 152 | 284 |
| Acciones simuladas | 33 | 22 |
| Verdaderos positivos | 10 | 1 |
| Falsos positivos | 23 | 21 |
| Falsos negativos | 142 | 283 |
| Verdaderos negativos | 4.542 | 15.538 |
| Costo del sistema | 1.443 | 2.851 |
| Costo del baseline | 1.520 | 2.840 |
| Reducción relativa de costo | 5,07 % | -0,39 % |

En test, KNN obtuvo ROC-AUC 0,578361, PR-AUC 0,026389, Log-loss 0,092962 y recall 0,35 %. La ventaja operacional del período de selección no se mantuvo. El intervalo bootstrap descriptivo del 95 % para la reducción de costo fue aproximadamente [-1,315 %; 0,189 %]. Por tanto, no se recomienda implementar automáticamente la política estudiada sin una evaluación prospectiva adicional.

## 8. Salidas y verificación de la reproducción

Las salidas originales se preservan. Cada ejecución nueva genera `reproduccion_integral/ejecucion_*`, que contiene sus propios `codigo/`, `datos/`, `resultados/`, `figuras/` y `registros/`.

Dentro de la copia creada, consultar:

- `registros/avance.csv`: estado, tiempo y registro de cada etapa.
- `registros/estado_final.txt`: resultado de la ejecución.
- `registros/comparacion_referencia.csv`: comparación con los CSV de referencia disponibles.
- `registros/fuentes.csv`, `registros/versiones_paquetes.csv` y `registros/entorno.txt`: integridad de las fuentes y entorno.
- `registros/*.log`: mensajes completos de cada proceso de R.
- `resultados/entrega/`: 23 archivos de evidencia, incluido el manifiesto `23_manifiesto_entrega.csv`.
- `figuras/entrega/`: 14 figuras seleccionadas.

Los archivos `01_validacion_modelos.csv`, `02_politica_modelos.csv`, `03_politica_vs_test.csv`, `04_metricas_test.csv`, `06_incertidumbre.csv`, `07_subgrupos.csv` y `10_importancia.csv` son referencias centrales para interpretar las conclusiones.

El 23/12/2026 se verificó en RStudio una ejecución integral nueva, sin reanudaciones, con el siguiente resultado de consola:

```text
[OK] 19 etapas ejecutadas en sesiones limpias.
[OK] Test reproducido: 15843 reservas | costo sistema 2851 | baseline 2840.
[OK] 23 archivos de evidencia | 14 figuras.
[OK] CSV de referencia coincidentes: 20 de 20
REPRODUCCION INTEGRAL COMPLETADA. Originales conservados.
```

El ejecutor compara valores y esquemas de CSV, con tolerancia numérica de 1e-7 para la comparación de tablas, y no exige identidad binaria de imágenes u otros archivos generados. Si no se incluyen las 20 referencias originales, la comparación será parcial o no disponible, aunque se conservarán los controles principales. Para repetir la verificación completa, mantener los CSV de referencia originales y `resultados/test_final/03_predicciones_test.csv`.

Ante un error, consultar la ruta de la copia y el archivo de registro que informa la consola. Conservar los originales y no editar las métricas ni utilizar el test para modificar el sistema.

## 9. Limitaciones, atribución y uso de IA

- La elegibilidad se aproxima retrospectivamente con fechas de estado final; no hay un historial de estados que permita verificar que todas las reservas estaban activas al corte. En producción se requeriría una instantánea del PMS disponible al instante de decisión.
- No es posible certificar individualmente la disponibilidad temporal de todos los atributos modificables. Los registros idénticos no necesariamente corresponden a duplicados técnicos.
- Los datos proceden de dos hoteles y períodos históricos; la evaluación no garantiza transferencia a otros establecimientos ni períodos. Existió exposición previa a información global del dataset y a un proyecto antecedente. El test se reserva para la selección del flujo reconstruido, pero no constituye una evaluación externa completamente ciega.
- Los costos y la capacidad corresponden a escenarios supuestos. No representan pérdidas monetarias observadas ni eficacia causal de la intervención.
- El código y la documentación se desarrollaron con apoyo de ChatGPT para revisión metodológica, programación, depuración e interpretación. Las etapas y la reproducción integral fueron ejecutadas en RStudio por el equipo, y los resultados se contrastaron con las salidas de consola. Las contribuciones individuales deberán describirse de forma veraz en el registro correspondiente.
- Se utilizó como antecedente el proyecto del Grupo 8, del cual procede la copia del CSV y cuya metodología se revisó para la reconstrucción. La reutilización está sujeta a la autorización académica del profesor; este documento no implica que dicha autorización haya sido concedida. Antes de la entrega se debe confirmar el permiso, la atribución apropiada y el cumplimiento de las reglas de originalidad del encargo.

## 10. Fuente de datos

Antonio, N., de Almeida, A. y Nunes, L. (2019). Hotel booking demand datasets. *Data in Brief, 22*, 41–49. https://doi.org/10.1016/j.dib.2018.11.126

Distribución utilizada: Hotel Booking Demand, Jesse Mostipak, Kaggle. https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand

Consultar `DATASET_README.md` para la documentación de la versión combinada y la licencia CC BY 4.0 declarada por la distribución.
