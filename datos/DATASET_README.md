# DATASET_README

**Proyecto Integrador — Caso 2: Clasificación Supervisada**  
Estadística Aplicada · Ingeniería Industrial · Universidad de Santiago de Chile

**Proyecto:** Predicción de cancelaciones tardías de reservas hoteleras e inasistencias.  
**Versión:** 1.0 — 16/12/2026. Documentación previa al modelamiento.

## 1. Identificación y procedencia

| Campo | Detalle |
|---|---|
| Nombre | Hotel Booking Demand |
| Autores originales | Nuno Antonio, Ana de Almeida y Luis Nunes |
| Publicación | Data in Brief, 22, 41–49 (2019) |
| DOI | `https://doi.org/10.1016/j.dib.2018.11.126` |
| Texto completo | `https://pmc.ncbi.nlm.nih.gov/articles/PMC6297060/` |
| Distribución | Jesse Mostipak, Kaggle; versión combinada y preparada por Thomas Mock y Antoine Bichat para TidyTuesday (11/02/2020), según la ficha de Kaggle |
| Descarga | `https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand` |
| Licencia declarada en Kaggle | CC BY 4.0 (`https://creativecommons.org/licenses/by/4.0/`) |
| Archivo de trabajo | `datos/hotel_bookings.csv` |
| Tamaño comprobado | 16.855.599 bytes (16,86 MB decimales) |
| SHA-256 del archivo recibido | `7c2ae42a7353905ea136e5c2287f17c92c5435826598bfbb8491c6f0c7b1fc06` |

La publicación presenta dos bases de 31 variables extraídas de sistemas de gestión hotelera (PMS). La distribución combinada añade `hotel` para distinguir los establecimientos. Se utiliza la copia CSV incluida en el proyecto de referencia del Grupo 8, sin modificar sus bytes. Se comprobó su estructura y se consultó la ficha pública; no se realizó una comparación byte a byte con una descarga nueva de Kaggle.

## 2. Descripción general

| Característica | Valor comprobado en el CSV |
|---|---|
| Observaciones | 119.390 |
| Columnas | 32, incluida la respuesta |
| City Hotel (Lisboa) | 79.330 |
| Resort Hotel (Algarve) | 40.060 |
| Fechas de llegada previstas | 01/07/2015 a 31/08/2017 |
| Fechas de estado final | 17/10/2014 a 14/09/2017 |

Unidad: una reserva, no un huésped, una habitación ni una noche. No se dispone de identificadores únicos de cliente o reserva ni de los historiales completos del PMS. Los códigos de intermediarios no identifican huéspedes. Se trata de registros históricos de dos establecimientos, no de una muestra aleatoria de todos los hoteles portugueses.

## 3. Problema, instante de predicción y población

El área de Reservas y Revenue Management requiere priorizar confirmaciones preventivas para gestionar habitaciones potencialmente no utilizadas. La predicción no autoriza cancelar reservas automáticamente.

- Corte: cierre del día anterior a la llegada prevista (`fecha_corte = fecha_llegada - 1 día`).
- Horizonte: desde el corte hasta la llegada prevista y la constatación del desenlace (cancelación tardía o inasistencia). La fecha de cierre administrativo puede ser posterior; no se dispone de hora ni de historial completo de estados.
- Población objetivo: reservas activas al corte de establecimientos comparables. La evaluación histórica representa únicamente los dos hoteles observados; transportar el modelo a otros hoteles o períodos requiere validación adicional.
- Los autores reconstruyeron atributos usando registros de cambios con referencia al día anterior a la llegada, cuando estaban disponibles (sección de métodos y tabla 1 del artículo). Algunas variables proceden de transacciones u otras tablas. No es posible certificar individualmente su timestamp con el CSV.

## 4. Variable objetivo y elegibilidad

`is_canceled` es una respuesta binaria: 1 = cancelación o inasistencia (clase positiva); 0 = reserva no cancelada. La correspondencia con `reservation_status` se verificó sin discrepancias en el CSV.

| Estado final | Clase | Base original | Muestra preliminar |
|---|---:|---:|---:|
| Canceled | 1 | 43.017 | 564 |
| No-Show | 1 | 1.207 | 1.093 |
| Check-Out | 0 | 75.166 | 69.251 |
| Total | | 119.390 | 70.908 |

Regla retrospectiva aprobada: construir la fecha de llegada a partir de año, mes y día; conservar reservas con `lead_time >= 1` y `reservation_status_date >= fecha_llegada`, con etiqueta y fechas válidas. No se eliminan todavía registros por duplicación, ocupación cero o extremos.

| Paso de inclusión | Registros |
|---|---:|
| Base original | 119.390 |
| Exclusión por anticipación menor a un día | 6.345 |
| Exclusión por estado final anterior a la llegada entre las restantes | 42.137 |
| Elegibles preliminares | 70.908 |

La regla aproxima el conjunto de reservas activas al corte; no demuestra que efectivamente estuvieran activas. En producción la elegibilidad debe determinarse consultando el estado vigente en el PMS al corte, nunca el estado futuro. La fecha final puede representar cierre administrativo y no el momento efectivo de la cancelación. La falta de historial impide validar esa aproximación y el posible sesgo de selección asociado. Para los no cancelados se adopta conservadoramente la fecha de estado final como fecha de maduración de etiqueta, aunque el check-in pueda haber ocurrido antes.

| Grupo | Original: positivos / total | Elegibles: positivos / total | Prevalencia elegible |
|---|---:|---:|---:|
| City Hotel | 33.102 / 79.330 | 1.198 / 44.590 | 2,69 % |
| Resort Hotel | 11.122 / 40.060 | 459 / 26.318 | 1,74 % |
| Total | 44.224 / 119.390 | 1.657 / 70.908 | 2,34 % |

La prevalencia global original es 37,04 %. La muestra elegible presenta un desbalance pronunciado. La exactitud descriptiva de predecir siempre negativo en esa muestra sería 97,66 %, con recall cero. No corresponde a una métrica de validación ni a un resultado del test. El baseline probabilístico deberá estimar la prevalencia exclusivamente con los datos de entrenamiento de cada ajuste.

## 5. Diccionario de variables

Los rangos, niveles y faltantes siguientes corresponden al CSV completo, no a los datos de entrenamiento. Tipos conceptuales: entero (conteo o calendario), nominal (categorías sin orden), binario (categoría 0/1), real (magnitud), fecha. Los códigos numéricos de agencia y empresa son nominales.

Rol propuesto, anterior al entrenamiento:

- **C:** candidato inicial, respaldado razonablemente por la fuente; disponibilidad al corte supuesta, no certificada. Los atributos modificables requieren una instantánea del PMS al corte para su uso real.
- **R:** reservado para revisión de disponibilidad temporal, dependencia o utilidad. Excluido del conjunto inicial de predictores; solo reconsiderar con evidencia documental y validación en desarrollo, nunca con test.
- **E:** excluido como predictor por información del desenlace o riesgo temporal no resuelto.
- **Y:** respuesta. **T:** metadato temporal para partición; puede originar atributos de calendario conocidos al corte.

| Variable | Tipo / unidad | Significado y ventana de información | Rango o niveles observados | Faltantes | Rol |
|---|---|---|---|---:|---|
| `hotel` | Nominal | Establecimiento de la reserva; conocido al corte | City Hotel, Resort Hotel | 0 | C / subgrupo |
| `is_canceled` | Binario | Desenlace verificado después del corte | 0, 1 | 0 | Y |
| `lead_time` | Entero / días | Anticipación desde registro hasta llegada prevista; fecha prevista al corte | 0–737 | 0 | C |
| `arrival_date_year` | Entero / año | Año de llegada prevista | 2015–2017 | 0 | T |
| `arrival_date_month` | Nominal / mes | Mes de llegada prevista; calendario al corte | 12 meses | 0 | C / T |
| `arrival_date_week_number` | Entero / semana | Semana de llegada prevista | 1–53 | 0 | T |
| `arrival_date_day_of_month` | Entero / día | Día de llegada prevista | 1–31 | 0 | T |
| `stays_in_weekend_nights` | Entero / noches | Noches de sábado y domingo; usar solo versión planificada al corte, no noches efectivas | 0–19 | 0 | R |
| `stays_in_week_nights` | Entero / noches | Noches de lunes a viernes; misma restricción de planificación | 0–50 | 0 | R |
| `adults` | Entero / personas | Adultos asociados a la reserva; composición declarada, modificable | 0–55 | 0 | C |
| `children` | Entero / personas | Niños asociados a la reserva; composición declarada, modificable | 0–10 | 4 | C |
| `babies` | Entero / personas | Bebés asociados a la reserva; composición declarada, modificable | 0–10 | 0 | C |
| `meal` | Nominal | Plan de alimentación contratado al corte; modificable | BB, HB, FB, SC, Undefined | 0 | C |
| `country` | Nominal | País de origen registrado; puede corregirse al check-in | 177 niveles no faltantes | 488 | R |
| `market_segment` | Nominal | Segmento comercial de la reserva al corte | Aviation, Complementary, Corporate, Direct, Groups, Offline TA/TO, Online TA, Undefined | 0 | C |
| `distribution_channel` | Nominal | Canal de distribución de la reserva al corte | Corporate, Direct, GDS, TA/TO, Undefined | 0 | C |
| `is_repeated_guest` | Binario | Perfil de huésped recurrente según historial previo al registro | 0, 1 | 0 | C |
| `previous_cancellations` | Entero / reservas | Cancelaciones de reservas anteriores; se requiere comprobar que sus desenlaces eran conocidos al corte | 0–26 | 0 | R |
| `previous_bookings_not_canceled` | Entero / reservas | Reservas anteriores no canceladas; misma condición de maduración histórica | 0–72 | 0 | R |
| `reserved_room_type` | Nominal | Tipo de habitación solicitado en la reserva al corte; código anonimizado | A, B, C, D, E, F, G, H, L, P | 0 | C |
| `assigned_room_type` | Nominal | Tipo de habitación asignado; puede variar en check-in | A, B, C, D, E, F, G, H, I, K, L, P | 0 | R |
| `booking_changes` | Entero / cambios | Cambios acumulados; definición de origen abarca hasta check-in o cancelación | 0–21 | 0 | E |
| `deposit_type` | Nominal | Categoría de depósito construida con pagos previos a llegada o cancelación; sin hora verificable | No Deposit, Non Refund, Refundable | 0 | R |
| `agent` | Nominal / código | Intermediario asociado; códigos anonimizados y posible dependencia | 333 códigos, 1–535 | 16.340 | R |
| `company` | Nominal / código | Entidad responsable de la reserva o pago; elevada ausencia estructural | 352 códigos, 6–543 | 112.593 | R |
| `days_in_waiting_list` | Entero / días | Espera hasta confirmación; no consta fecha de confirmación para todos los casos | 0–391 | 0 | R |
| `customer_type` | Nominal | Modalidad contractual o agrupación de la reserva al corte | Contract, Group, Transient, Transient-Party | 0 | C |
| `adr` | Real / importe por noche | Tarifa diaria calculada con transacciones y noches; no consta que corresponda al precio cotizado al corte | −6,38–5.400 | 0 | E |
| `required_car_parking_spaces` | Entero / plazas | Estacionamientos solicitados; momento efectivo de registro incierto | 0–8 | 0 | E |
| `total_of_special_requests` | Entero / solicitudes | Solicitudes acumuladas; pueden modificarse después del corte | 0–5 | 0 | R |
| `reservation_status` | Nominal | Estado final, posterior al corte; auditoría de etiquetas | Canceled, Check-Out, No-Show | 0 | E |
| `reservation_status_date` | Fecha / día | Fecha del estado final; solo elegibilidad retrospectiva y maduración de etiqueta | 2014-10-17 a 2017-09-14 | 0 | E / T |

BB = alojamiento y desayuno; HB = media pensión; FB = pensión completa; SC = sin plan de comidas. La tabla 1 del artículo agrupa Undefined/SC como ausencia de paquete de alimentación; se propone documentar esa recodificación, no interpretar Undefined de `meal` automáticamente como dato perdido. En canal y segmento, Undefined se mantiene inicialmente como categoría de información no especificada. No se garantiza la moneda del ADR a partir del CSV; por prudencia no se asigna una moneda sin documentación adicional.

La lista inicial contiene 12 predictores candidatos: `hotel`, `lead_time`, `arrival_date_month`, `adults`, `children`, `babies`, `meal`, `market_segment`, `distribution_channel`, `is_repeated_guest`, `reserved_room_type`, `customer_type`. Los atributos de huéspedes, alimentación y habitación reservada tienen respaldo de los registros de cambios, pero están sujetos a verificación de procedencia y sensibilidad. El mínimo sugerido de ocho variables informativas se evaluará en desarrollo; cantidad de columnas no equivale a señal predictiva. No se usarán identificadores de fila, estado final ni fecha final como predictores. La lista es una propuesta conservadora, no una selección estadística definitiva.

## 6. Calidad y riesgos

### 6.1. Ausencias

| Variable | Conteo | Porcentaje sobre 119.390 | Tratamiento inicial propuesto |
|---|---:|---:|---|
| `company` | 112.593 | 94,31 % | No aplicable según documentación; excluir inicialmente por rol R |
| `agent` | 16.340 | 13,69 % | Sin intermediario registrado; no equivale necesariamente a canal Direct |
| `country` | 488 | 0,41 % | Origen no informado; no deducir nacionalidad |
| `children` | 4 | 0,0034 % | Revisar; imputación aprendida en cada fold si procede, sin confundir ausencia con cero |

El artículo distingue los códigos NULL de agencia/empresa como no aplicables. Las ausencias reales y estructurales se documentarán por separado. No se imputarán ni se agruparán niveles usando estadísticas globales.

### 6.2. Registros idénticos

Hay 31.994 filas adicionales idénticas a una anterior (26,80 % de la base); 40.165 filas pertenecen a grupos de registros idénticos si se cuentan también las primeras apariciones. En la muestra preliminar hay 11.740 filas adicionales idénticas. No es posible establecer si se trata de errores o reservas legítimamente iguales. Se conservarán inicialmente; en desarrollo se revisará la dependencia y se hará un análisis de sensibilidad predefinido. La partición temporal por fecha completa evita repartir una misma fecha entre conjuntos. No elimina toda dependencia entre reservas de un cliente, grupo o agencia.

### 6.3. Anomalías

Se verificaron 180 registros con los tres conteos de ocupantes iguales a cero, 715 con cero noches totales, ADR entre −6,38 y 5.400 (mediana 94,575) y hasta 55 adultos. No se presume que sean errores: podrían reflejar operaciones especiales, ajustes contables o grupos. Se registrarán y se justificarán exclusiones con criterios operacionales previos al ajuste. Los faltantes en ocupación no se convertirán en cero para este conteo.

El proyecto de referencia ya documentó una asociación extrema entre estacionamiento y cancelación en la base completa (7.416 registros con plaza solicitada). Esto constituye una alerta, no una demostración de registro al check-in. Se excluye preventivamente la variable debido a la incertidumbre de su disponibilidad; no se optimizará la selección según ese resultado global.

### 6.4. Limitaciones

- Dependencia no identificable por cliente, grupo o reserva; no es válido asumir independencia de todas las filas.
- Posible fuga residual por reconstrucción histórica imperfecta y atributos modificados en check-in. La publicación advierte sobre estos cambios.
- Posible sesgo por aproximación de reservas activas y por fecha administrativa de desenlace.
- Dos hoteles y período histórico limitado; riesgo de cambios de demanda, canales y prevalencia.
- La predicción identifica riesgo, no demuestra causas ni estima el efecto causal de contactar al cliente. No se conocen costos reales, respuesta al contacto ni disponibilidad de personal.

## 7. Protocolo de uso y validación

1. Preservar el CSV original; leer mediante rutas relativas. Crear una clave técnica de fila únicamente para trazabilidad.
2. Aplicar reglas deterministas de elegibilidad y registrar cada exclusión. Definir fechas de corte y de maduración antes de modelar.
3. Reservar un bloque cronológico final por fecha de corte. En cada ajuste temporal utilizar solo etiquetas cuyo estado final ya estuviera registrado antes del inicio de la ventana de evaluación. No mezclar fechas ni usar etiquetas futuras. Fechas de partición y número de folds se fijarán en el script de partición, sin optimizarlos por resultados del test.
4. Restringir el análisis exploratorio que informa decisiones, el ajuste de preprocesamiento, la selección y el reequilibrio al desarrollo; aplicar transformaciones dentro de cada fold. No balancear las muestras de evaluación. Usar resamples comunes y semillas.
5. Comparar baseline probabilístico y modelos exigidos. Calibrar utilizando predicciones fuera de muestra con prevalencia representativa; evaluar calibración en datos no utilizados para ajustarla. Reportar ROC-AUC, PR-AUC, log-loss, Brier, precision, recall, F1 y costo, con incertidumbre apropiada a la dependencia temporal.
6. Elegir umbral o top-k usando costos relativos FP/FN y cupos diarios predefinidos por hotel; incluir un análisis de sensibilidad. Comparar con baseline bajo restricciones comparables. No interpretar los escenarios como ahorros reales observados.
7. Congelar variables, preparación, hiperparámetros, calibración y política; evaluar exclusivamente el sistema seleccionado frente al baseline en el bloque final, también por hotel. No modificarlo a partir del test.

**Advertencia de integridad:** la base histórica completa ya fue inspeccionada para verificar documentación, recuentos globales y elegibilidad; el trabajo de referencia también incluye resultados sobre ella. Por tanto, el bloque final no será completamente ciego en sentido estricto. Se documentará esta exposición previa, se fijará un protocolo antes de ajustar modelos y no se consultarán resultados específicos del bloque final para seleccionar. Para una evaluación estrictamente independiente se necesitarían datos nuevos no inspeccionados. No se afirmará que el proyecto está libre de toda fuga.

## 8. Comprobación reproducible en RStudio

Este bloque reproduce controles deterministas de documentación sobre el CSV original. No entrena modelos ni reemplaza los scripts de auditoría y partición. Ejecutarlo desde la raíz del proyecto. Requiere únicamente R base. Los conteos fueron verificados por lectura y cálculo directo del CSV; este bloque R queda pendiente de ejecución en RStudio.

```r
ruta <- file.path("datos", "hotel_bookings.csv")
stopifnot(file.exists(ruta))
datos <- read.csv(ruta, na.strings = c("NA", "NULL", ""),
                  stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(nrow(datos) == 119390L, ncol(datos) == 32L)
mes <- match(datos$arrival_date_month, month.name)
fecha_llegada <- as.Date(sprintf("%04d-%02d-%02d",
                                datos$arrival_date_year, mes,
                                datos$arrival_date_day_of_month))
fecha_final <- as.Date(datos$reservation_status_date, format = "%Y-%m-%d")
stopifnot(!anyNA(fecha_llegada), !anyNA(fecha_final),
          !anyNA(datos$is_canceled), !anyNA(datos$lead_time),
          all(datos$is_canceled %in% c(0, 1)),
          all(datos$is_canceled == as.integer(
            datos$reservation_status %in% c("Canceled", "No-Show"))))
elegible <- datos$lead_time >= 1 & fecha_final >= fecha_llegada
stopifnot(sum(elegible) == 70908L,
          sum(datos$is_canceled[elegible]) == 1657L)
print(colSums(is.na(datos)))
print(sum(duplicated(datos)))
print(table(datos$reservation_status, datos$is_canceled))
print(table(datos$hotel[elegible], datos$is_canceled[elegible]))
```

Estos controles corresponden únicamente a la versión de datos indicada en la sección 1. Registrar cualquier diferencia antes de modificar las comprobaciones. En el flujo definitivo, los resúmenes analíticos específicos de cada conjunto se generarán con las restricciones de la sección 7.

## 9. Archivos, atribución y condiciones de uso

```text
Proyecto_Hotel_Corregido/
  DATASET_README.md
  datos/
    hotel_bookings.csv
```

Conservar el CSV sin alteraciones; guardar resultados y derivados fuera de `datos/`. Toda transformación debe registrarse en código. La licencia CC BY 4.0 permite reutilización con atribución e indicación de cambios. Este proyecto tiene finalidad académica, sin garantía de exactitud contra los PMS originales. Respetar la anonimización; no intentar identificar clientes o establecimientos concretos.

**Referencias**

1. Antonio, N., de Almeida, A. y Nunes, L. (2019). Hotel booking demand datasets. Data in Brief, 22, 41–49. `https://doi.org/10.1016/j.dib.2018.11.126`. Consultar especialmente la tabla 1 y la sección de métodos.
2. Mostipak, J. (s. f.). Hotel booking demand [dataset]. Kaggle. `https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand`. Licencia CC BY 4.0; consultado el 16/12/2026.
3. Universidad de Santiago de Chile. (2026). Enunciado, guía y rúbrica del Caso 2 de Estadística Aplicada (material oficial del curso).
4. Grupo 8. (s. f.). DATASET_README.md y hotel_bookings.csv (proyecto académico facilitado por un integrante). Antecedente metodológico de esta revisión; la reutilización académica requiere autorización del docente y reconocimiento de los aportes reales.

**Estado de verificación:** estructura, conteos, rangos y elegibilidad preliminar comprobados en el archivo recibido; documentación de origen consultada. No se ha entrenado ningún modelo ni obtenido métricas de generalización. Pendientes: autorización académica, auditoría definitiva, partición temporal, confirmación de predictores y ejecución del código R. La documentación se actualizará con las decisiones verificadas de esas etapas.
