# Configuración central del proyecto (sin entrenamiento ni preprocesamiento).
# Ejecutar los scripts desde la raíz del proyecto RStudio.
config <- list(
  ruta_datos = file.path("datos", "hotel_bookings.csv"),
  ruta_resultados = "resultados",
  ruta_figuras = "figuras",
  semilla = 2026L,
  bytes_esperados = 16855599,
  md5_esperado = "5bf588c5a949443e021fb7c847d31b27",
  filas_documentadas = 119390L,
  columnas_esperadas = c(
    "hotel", "is_canceled", "lead_time",
    "arrival_date_year", "arrival_date_month", "arrival_date_week_number",
    "arrival_date_day_of_month", "stays_in_weekend_nights", "stays_in_week_nights",
    "adults", "children", "babies",
    "meal", "country", "market_segment",
    "distribution_channel", "is_repeated_guest", "previous_cancellations",
    "previous_bookings_not_canceled", "reserved_room_type", "assigned_room_type",
    "booking_changes", "deposit_type", "agent",
    "company", "days_in_waiting_list", "customer_type",
    "adr", "required_car_parking_spaces", "total_of_special_requests",
    "reservation_status", "reservation_status_date"
  ),
  respuesta = "is_canceled",
  clase_positiva = 1L,
  anticipacion_minima_dias = 1L
)
# Las fechas de partición, hiperparámetros y política se fijarán en etapas
# posteriores, antes de consultar los resultados del bloque final.
