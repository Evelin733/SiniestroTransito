###############################################################################

# ANÁLISIS Y PRONÓSTICO DE SINIESTROS DE TRÁNSITO DIARIOS EN PICHINCHA (2024)
# Marco fpp3: organizar -> visualizar -> especificar -> estimar -> evaluar 

###############################################################################
library(readxl)
library(fpp3) # incluye tsibble, lubridate, dplyr, ggplot2, feasts, fable

theme_set(theme_minimal())

# >>>>>>> ORGANIZACIÓN DE LOS DATOS <<<<<<<< 

# 1. LECTURA DE LA BASE --------------------------------------------------------

# Cada fila de la base es un siniestro registrado por el INEC
df <- read_excel("Data/12. BDD_diciembre_2024_final_SM.xlsx", sheet = "BDD_2024")

n_inicial <- nrow(df) #registros iniciales

n_inicial

# 2. CONVERSIÓN DE FECHA (texto o número de Excel)------------------------------

# Excel guarda las fechas como números (días desde 1899-12-30) o como texto;
# se unifican a formato Date

if(is.numeric(df$FECHA)){
  df$FECHA <- as.Date(df$FECHA, origin = "1899-12-30")
} else{
  df$FECHA <- parse_date_time(
    as.character(df$FECHA), orders = c("dmy", "ymd", "mdy", "db", "Ymd")
  ) |> as.Date()
}

range(df$FECHA, na.rm = TRUE) #Calcula la fecha mínima y máxima evitando huecos

# 3. LIMPIEZA ------------------------------------------------------------------

# Se eliminan registros sin fecha o sin provincia (no se pueden asignar a una serie)
df_limpio <- df |>
  filter(!is.na(FECHA), !is.na(PROVINCIA), PROVINCIA != "", PROVINCIA != "NA")

n_limpio <- nrow(df_limpio)
n_eliminadas <- n_inicial - n_limpio
print(paste("Filas iniciales:", n_inicial))
print(paste("Filas después de limpiar:", n_limpio))
print(paste("Filas eliminadas:", n_eliminadas))

# 4. CONTEO DIARIO POR PROVINCIA------------------------------------------------

# Se pasa de "un siniestro por fila" a "total de siniestros por día y provincia"

df_agrupado <- df_limpio |>
  group_by(FECHA, PROVINCIA) |>
  summarise(total_siniestros = n(), .groups = "drop") # Cada grupo(provincia) en una sola fila

# 5. CONVERSIÓN A TSIBBLE (todas las provincias)--------------------------------

# index = FECHA (tiempo), key = PROVINCIA (una serie por provincia).
# fill_gaps agrega con 0 los días sin registros: un día sin fila significa
# "cero siniestros", no "dato faltante"

ts_datos <- df_agrupado |>
  mutate(PROVINCIA = as.factor(PROVINCIA)) |> #Las categorías (14 provincias)
  as_tsibble(index = FECHA, key = PROVINCIA) |>
  fill_gaps(total_siniestros = 0, .full = TRUE) #Rellena las filas con 0 para todo el rango temporal

# Comprobaciones
n_keys(ts_datos )       # número de provincias (series)
range(ts_datos$FECHA)   # 01-ene-2024 a 31-dic-2024
has_gaps(ts_datos)      # debe dar FALSE: no quedan huecos

# 6. DÍAS RELLENADOS POR fill_gaps (todas las provincias)-----------------------

# 2024 es bisiesto: 366 días por serie
dias_prov <- df_agrupado |>
  count(PROVINCIA, name = "dias_con_registro") |>
  mutate(dias_rellenados = 366 - dias_con_registro)

dias_prov |> filter(PROVINCIA %in% c("PICHINCHA", "GUAYAS"))
nrow(ts_datos) - nrow(df_agrupado)   # ceros añadidos por fill_gaps en las 24 provincias

# 7. SERIE DE PICHINCHA---------------------------------------------------------

pichincha <- ts_datos |>
  filter(PROVINCIA == "PICHINCHA")

# Estadísticos descriptivos 
resumen_pichincha <- pichincha |>
  as_tibble() |>
  summarise(
    total  = sum(total_siniestros),
    media  = mean(total_siniestros),
    sd     = sd(total_siniestros),
    minimo = min(total_siniestros),
    maximo = max(total_siniestros)
  )

# 8. SERIE DE GUAYAS------------------------------------------------------------

guayas <- ts_datos |>
  filter(PROVINCIA == "GUAYAS")

resumen_guayas <- guayas |>
  as_tibble() |>
  summarise(
    total  = sum(total_siniestros),
    media  = mean(total_siniestros),
    sd     = sd(total_siniestros),
    minimo = min(total_siniestros),
    maximo = max(total_siniestros)
  )
resumen_guayas


# 9A. GRÁFICO COMPARATIVO PICHINCHA VS. GUAYAS

ts_datos |>
  filter(PROVINCIA %in% c("PICHINCHA", "GUAYAS")) |>
  autoplot(total_siniestros) +
  facet_grid(PROVINCIA ~ .) +
  scale_colour_manual(values = c(PICHINCHA = "#76162F", GUAYAS = "#C9A227")) +
  labs(title = "Siniestros diarios, 2024", x = "Fecha", y = "Total de siniestros") +
  theme(legend.position = "none")
# Guardar el gráfico
#ggsave("fig_pichincha_guayas.png", width = 7, height = 4.5, dpi = 300)


# 9B. EXPLORACIÓN DE PICHINCHA: DESCOMPOSICIÓN STL Y ACF ---------------------

# Descomposición STL (tendencia, estacionalidad y residuo).
# Con datos diarios y un solo año, STL detecta solo el período semanal
dcmp_pichincha <- pichincha |>
  model(
    stl = STL(total_siniestros)
  ) |>
  components()

#png("fig_stl_pichincha.png", width = 1800, height = 1200, res = 220)
dcmp_pichincha |>
  autoplot() +
  labs(
    title = "Descomposición STL: siniestros diarios en Pichincha (2024)",
    x = "Fecha",
    y = "Total de siniestros"
  )
#dev.off()

# Función de autocorrelación (ACF) hasta 28 días (4 semanas).
# Los picos en 7, 14, 21 y 28 indican patrón semanal.
#png("fig_acf_pichincha.png", width = 1800, height = 1000, res = 220)
pichincha |>
  ACF(total_siniestros, lag_max = 28) |>
  autoplot() +
  labs(
    title = "Función de autocorrelación (ACF): siniestros en Pichincha",
    x = "Retardo (días)",
    y = "ACF"
  )
#dev.off()

# 9C. FUERZA DE TENDENCIA Y ESTACIONALIDAD  -----------------------------

# Mide cuánto aporta cada componente, entre 0 y 1:
#   F_T = max(0, 1 - Var(R) / Var(T + R))      F_S = max(0, 1 - Var(R) / Var(S + R))
# Valores cercanos a 1 = componente fuerte. Da un número para citar en la
# diapositiva de STL en lugar de la lectura visual de las barras grises.
pichincha |>
  features(total_siniestros, feat_stl) |>
  select(PROVINCIA, trend_strength, starts_with("seasonal_"))


# 9D. PATRÓN POR DÍA DE LA SEMANA  ---------------------------------------

pichincha |>
  as_tibble() |>
  mutate(dia_semana = wday(FECHA, label = TRUE, week_start = 1)) |>
  group_by(dia_semana) |>
  summarise(media = mean(total_siniestros), sd = sd(total_siniestros))

pichincha |>
  gg_season(total_siniestros, period = "week") +
  labs(x = "Día de la semana", y = "Total de siniestros")

#ggsave("fig_estacional_semana.png", width = 7, height = 4, dpi = 300)


# >>>>>>> ESPECIFICAR Y AJUSTAR LOS MODELOS <<<<<<<< 

# 10. PARTICIÓN 80% ENTRENAMIENTO / 20% PRUEBA ----------------------------------

# Partición cronológica: el modelo se
# ajusta con el pasado y se evalúa con un futuro que no vio
n_total <- nrow(pichincha)
n_train <- floor(0.80 * n_total)

train <- pichincha |> slice(1:n_train)
test  <- pichincha |> slice((n_train + 1):n_total)

nrow(train); nrow(test)                 # 292 y 74 días
range(train$FECHA); range(test$FECHA)   # 01-ene a 18-oct | 19-oct a 31-dic

fecha_corte <- max(train$FECHA)

pichincha |>
  mutate(conjunto = if_else(FECHA <= fecha_corte, "Entrenamiento (80%)", "Prueba (20%)")) |>
  ggplot(aes(x = FECHA, y = total_siniestros, colour = conjunto)) +
  geom_line() +
  geom_vline(xintercept = as.numeric(fecha_corte), linetype = "dashed") +
  scale_colour_manual(values = c("Entrenamiento (80%)" = "#76162F",
                                 "Prueba (20%)" = "#C9A227")) +
  labs(title = "Partición de la serie: entrenamiento y prueba",
       x = "Fecha", y = "Total de siniestros", colour = NULL) +
  theme(legend.position = "bottom")

#ggsave("fig_particion.png", width = 7, height = 4, dpi = 300)


# 11. AJUSTE DE LOS CINCO MODELOS (solo con el conjunto de entrenamiento) -------

# Cuatro métodos de referencia (cap. 5.2) + un modelo de regresión:
#   MEAN  : promedio del entrenamiento
#   NAIVE : último valor observado
#   SNAIVE: valor del mismo día de la semana anterior
#   RW + drift: último valor + cambio promedio histórico
#   TSLM  : tendencia lineal + 6 indicadoras de día de la semana
#           (season() con datos diarios usa período semanal por defecto)
fit <- train |>
  model(
    media              = MEAN(total_siniestros),
    ingenua            = NAIVE(total_siniestros),
    estacional_ingenua = SNAIVE(total_siniestros),
    deriva             = RW(total_siniestros ~ drift()),
    tendencia_lineal   = TSLM(total_siniestros ~ trend() + season())
  )

fit
report(fit |> select(tendencia_lineal))   # coeficientes de la regresión


# 12. PRONÓSTICOS SOBRE EL CONJUNTO DE PRUEBA -----------------------------------

fc <- fit |>
  forecast(h = nrow(test))   # 74 días


# >>>>>>> EVALUAR Y DIAGNOSTICAR <<<<<<<< 

# 13. PRECISIÓN DE LOS CINCO MODELOS EN EL CONJUNTO DE PRUEBA -------------------

# Se compara lo pronosticado con lo realmente ocurrido en los 74 días de prueba.
# RMSE y MAE están en siniestros/día; MASE y RMSSE son relativas a un
# pronóstico de referencia (menor que 1 = mejor que esa referencia)
tabla_precision <- accuracy(fc, pichincha) |>
  select(.model, RMSE, MAE, MAPE, MASE, RMSSE) |>
  arrange(RMSE)
tabla_precision


# 14. GRÁFICO: UN PANEL POR MODELO (ordenados del mejor al peor) ----------------

colores_modelos <- c(
  media              = "#7F7F7F",
  ingenua            = "#4C78A8",
  estacional_ingenua = "#C9A227",
  deriva             = "#59A14F",
  tendencia_lineal   = "#76162F"
)

fc |>
  autoplot(pichincha |> filter_index("2024-10-01" ~ .), level = NULL) +
  geom_vline(xintercept = as.numeric(fecha_corte), linetype = "dashed") +
  facet_wrap(vars(factor(.model, levels = tabla_precision$.model)), ncol = 3) +
  scale_colour_manual(values = colores_modelos) +
  labs(x = "Fecha", y = "Total de siniestros") +
  theme(legend.position = "none")

#ggsave("fig_pronosticos_5modelos.png", width = 12, height = 4.2, dpi = 300)


# 15. TRANSFORMACIÓN BOX-COX EN LOS TRES MEJORES MÉTODOS ------------------------

# Lambda estimado solo con el conjunto de entrenamiento (método de Guerrero),
# para no usar información de la prueba. Un lambda cercano a 0 equivale a log()
lambda_opt <- train |>
  features(total_siniestros, features = guerrero) |>
  pull(lambda_guerrero)
lambda_opt

pichincha |>
  autoplot(box_cox(total_siniestros, lambda_opt), colour = "#76162F") +
  labs(x = "Fecha", y = "Siniestros transformados")

#ggsave("fig_boxcox.png", width = 7, height = 3.5, dpi = 300)

# Cada método con y sin Box-Cox.
# fable retrotransforma automáticamente y ajusta el sesgo (media, no mediana)
fit_bc <- train |>
  model(
    tendencia_lineal      = TSLM(total_siniestros ~ trend() + season()),
    tendencia_lineal_bc   = TSLM(box_cox(total_siniestros, lambda_opt) ~ trend() + season()),
    estacional_ingenua    = SNAIVE(total_siniestros),
    estacional_ingenua_bc = SNAIVE(box_cox(total_siniestros, lambda_opt)),
    media                 = MEAN(total_siniestros),
    media_bc              = MEAN(box_cox(total_siniestros, lambda_opt))
  )

fc_bc <- fit_bc |> forecast(h = nrow(test))

# Precisión puntual
pt <- accuracy(fc_bc, pichincha) |>
  select(.model, RMSE, MAE, MAPE, MASE, RMSSE)

# Precisión de la distribución (intervalo del 80%):
#   CRPS    = error absoluto ponderado sobre toda la distribución (menor = mejor)
#   Winkler = ancho del intervalo + penalización si el real queda fuera (menor = mejor)
dist <- accuracy(fc_bc, pichincha,
                 list(crps = CRPS, winkler = winkler_score), level = 80) |>
  select(.model, crps, winkler)

tabla_bc <- left_join(pt, dist, by = ".model") |>
  arrange(RMSE)
tabla_bc

# Coeficientes del modelo ganador
report(fit_bc |> select(tendencia_lineal_bc))


# 16. LOS TRES MEJORES MODELOS --------------------------------------------------

top3 <- c("tendencia_lineal_bc", "tendencia_lineal", "media")

# a) Pronósticos con intervalo del 80%
fc_bc |>
  filter(.model %in% top3) |>
  autoplot(pichincha |> filter_index("2024-08-01" ~ .), level = 80) +
  geom_vline(xintercept = as.numeric(fecha_corte), linetype = "dashed") +
  facet_wrap(vars(factor(.model, levels = top3)), ncol = 1) +
  labs(x = "Fecha", y = "Total de siniestros") +
  theme(legend.position = "none")

ggsave("fig_top3.png", width = 7, height = 6, dpi = 300)

# b) Cobertura real del intervalo del 80% en el conjunto de prueba
#    (proporción de días reales dentro del intervalo; ideal = 0.80)
fc_bc |>
  filter(.model %in% top3) |>
  hilo(level = 80) |>
  as_tibble() |>
  left_join(test |> as_tibble() |> select(FECHA, real = total_siniestros), by = "FECHA") |>
  group_by(.model) |>
  summarise(cobertura = mean(real >= `80%`$lower & real <= `80%`$upper))


# 17. DIAGNÓSTICO DE RESIDUOS DEL MODELO GANADOR ---------------------------------

# Panel: residuos en el tiempo, ACF e histograma (cap. 5.4).
# Un buen modelo: residuos sin autocorrelación, media cero, varianza constante
# y (deseable) distribución normal
fit_bc |>
  select(tendencia_lineal_bc) |>
  gg_tsresiduals()

# Ljung-Box: lag = 14 (dos semanas, regla 2m del libro para datos estacionales);
# dof = 8 parámetros de la regresión (intercepto + tendencia + 6 días),
# por lo que los grados de libertad de la prueba son 14 - 8 = 6
fit_bc |>
  select(tendencia_lineal_bc) |>
  augment() |>
  features(.innov, ljung_box, lag = 14, dof = 8)

# Media de los residuos de innovación
# (con intercepto es ~0 por construcción: no prueba ausencia de sesgo)
fit_bc |>
  select(tendencia_lineal_bc) |>
  augment() |>
  as_tibble() |>
  summarise(media_residuos = mean(.innov, na.rm = TRUE))


# 17B. DIAGNÓSTICO DE RESIDUOS DE LOS CINCO MODELOS ---------------------

fit |>
  augment() |>
  as_tibble() |>
  group_by(.model) |>
  summarise(media_residuos = mean(.innov, na.rm = TRUE))

fit |>
  augment() |>
  features(.innov, ljung_box, lag = 14)

# Box-Pierce como contraste (el libro presenta ambas pruebas)
fit_bc |>
  select(tendencia_lineal_bc) |>
  augment() |>
  features(.innov, box_pierce, lag = 14, dof = 8)


# 17C. COEFICIENTES Y SIGNIFICANCIA DEL MODELO GANADOR ------------------------

# Coeficientes (en escala Box-Cox): muestra si la tendencia y los días
# de la semana son significativos
fit_bc |>
  select(tendencia_lineal_bc) |>
  tidy()

# Prueba F GLOBAL del modelo (tendencia + días juntos) y R2.
fit_bc |>
  select(tendencia_lineal_bc) |>
  glance() |>
  select(r_squared, adj_r_squared, statistic, p_value)


# 18. PRONÓSTICO DEL MODELO GANADOR CON INTERVALOS (80% y 95%) -------------------

fc_bc |>
  filter(.model == "tendencia_lineal_bc") |>
  autoplot(pichincha |> filter_index("2024-08-01" ~ .)) +
  geom_vline(xintercept = as.numeric(fecha_corte), linetype = "dashed") +
  labs(x = "Fecha", y = "Total de siniestros")

ggsave("fig_mejor_modelo.png", width = 7, height = 4, dpi = 300)

png("fig_residuos.png", width = 1800, height = 1100, res = 220)
fit_bc |>
  select(tendencia_lineal_bc) |>
  gg_tsresiduals()
dev.off()
