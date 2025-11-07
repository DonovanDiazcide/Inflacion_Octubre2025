# Pronóstico de Inflación por Componentes
# Modelos: ARIMA, ARIMAX, SARIMA, VAR

library(siebanxicor)
library(forecast)
library(tseries)
library(ggplot2)
library(vars)
library(lubridate)
library(dplyr)  # Cargar dplyr al final!!!

# CONFIGURACIÓN INICIAL

# Token de Banxico
token <- "f34e3708b5c1a50755fb3e232a80d426251c5246dcb25858c19f62d97e1f41c5"
setToken(token)

# Fechas
fecha_inicio <- "2010-01-01"
fecha_fin <- "2025-09-30"  


# DEFINIR COMPONENTES

# Componentes a pronosticar
componentes <- list(
  "SP66540" = "Alimentos, Bebidas y Tabaco",
  "SP74627" = "Mercancías no Alimenticias",
  "SP66542" = "Vivienda",
  "SP56339" = "Educación",
  "SP74629" = "Otros Servicios",
  "SP56385" = "Frutas y Verduras",
  "SP56386" = "Pecuarios",
  "SP56373" = "Energeticos",
  "SP74640" = "Tarifas Autorizadas por el Gobierno"
)

cat("PRONÓSTICO DE INFLACIÓN POR COMPONENTES\n")
cat("Componentes a pronosticar:", length(componentes), "\n")
for(id in names(componentes)) {
  cat("  -", id, ":", componentes[[id]], "\n")
}


# FUNCIÓN PARA EXTRAER DATOS

extraer_datos_banxico <- function(respuesta, nombre_serie = NULL) {
  if(is.list(respuesta) && !is.data.frame(respuesta)) {
    if(is.null(nombre_serie)) {
      nombre_serie <- names(respuesta)[1]
    }
    serie_data <- respuesta[[nombre_serie]]
    
    if(!is.null(serie_data$date) && !is.null(serie_data$value)) {
      df <- data.frame(
        fecha = as.Date(serie_data$date),
        dato = as.numeric(serie_data$value)
      )
      return(df)
    }
  }
  
  if(is.data.frame(respuesta)) {
    return(respuesta)
  }
  
  stop("No se pudo extraer los datos de la respuesta")
}

# DESCARGAR VARIABLES EXÓGENAS (COMÚN PARA TODOS LOS COMPONENTES)

cat("Descargando variables exógenas...\n")

# Tipo de cambio DIARIO
cat("- Tipo de cambio diario (SF43718)...\n")
tc_raw <- getSeriesData("SF43718", fecha_inicio, fecha_fin)
tc_raw <- extraer_datos_banxico(tc_raw, "SF43718")

tc <- tc_raw %>%
  mutate(
    fecha = as.Date(fecha),
    tc_valor = as.numeric(dato),
    anio = year(fecha),
    mes = month(fecha)
  ) %>%
  group_by(anio, mes) %>%
  summarise(
    tc = mean(tc_valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    fecha = as.Date(paste(anio, mes, "01", sep = "-")),
    tc_var = (tc / lag(tc) - 1) * 100
  ) %>%
  select(fecha, tc, tc_var)

# TIIE 28 días
cat("- TIIE 28 días (SF43936)...\n")
tiie_raw <- getSeriesData("SF43936", fecha_inicio, fecha_fin)
tiie_raw <- extraer_datos_banxico(tiie_raw, "SF43936")

tiie <- tiie_raw %>%
  mutate(
    fecha = as.Date(fecha),
    tiie_valor = as.numeric(dato),
    anio = year(fecha),
    mes = month(fecha)
  ) %>%
  group_by(anio, mes) %>%
  summarise(
    tiie = mean(tiie_valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(fecha = as.Date(paste(anio, mes, "01", sep = "-"))) %>%
  select(fecha, tiie)

cat("Variables exógenas descargadas exitosamente\n\n")

# FUNCIÓN PRINCIPAL: PRONOSTICAR UN COMPONENTE

pronosticar_componente <- function(serie_id, nombre_componente, 
                                   tc_data, tiie_data,
                                   verbose = TRUE) {
  
  if(verbose) {
    cat("\n")
    cat("========================================================\n")
    cat("PROCESANDO:", nombre_componente, "(", serie_id, ")\n")
    cat("========================================================\n")
  }
  
  tryCatch({
    # Descargar serie principal
    if(verbose) cat("Descargando serie...\n")
    datos_raw <- getSeriesData(serie_id, fecha_inicio, fecha_fin)
    datos_raw <- extraer_datos_banxico(datos_raw, serie_id)
    
    datos <- datos_raw %>%
      mutate(
        fecha = as.Date(fecha),
        valor = as.numeric(dato)
      ) %>%
      arrange(fecha) %>%
      select(fecha, valor)
    
    # Combinar con variables exógenas
    datos_completos <- datos %>%
      dplyr::left_join(tc_data, by = "fecha") %>%
      dplyr::left_join(tiie_data, by = "fecha") %>%
      dplyr::arrange(fecha)
    
    datos_completos <- na.omit(datos_completos)
    
    if(nrow(datos_completos) == 0) {
      stop("No hay datos suficientes después de combinar")
    }
    
    # Crear series de tiempo
    ts_data <- ts(datos_completos$valor, 
                  start = c(year(min(datos_completos$fecha)), month(min(datos_completos$fecha))),
                  frequency = 12)
    
    exog_tc <- ts(datos_completos$tc, 
                  start = c(year(min(datos_completos$fecha)), month(min(datos_completos$fecha))),
                  frequency = 12)
    
    exog_tc_var <- ts(datos_completos$tc_var, 
                      start = c(year(min(datos_completos$fecha)), month(min(datos_completos$fecha))),
                      frequency = 12)
    
    exog_tiie <- ts(datos_completos$tiie, 
                    start = c(year(min(datos_completos$fecha)), month(min(datos_completos$fecha))),
                    frequency = 12)
    
    xreg_matrix <- cbind(tc = exog_tc, tc_var = exog_tc_var, tiie = exog_tiie)
    
    var_data <- ts(datos_completos[, c("valor", "tc", "tc_var", "tiie")],
                   start = c(year(min(datos_completos$fecha)), month(min(datos_completos$fecha))),
                   frequency = 12)
    

# MODELOS
    
    if(verbose) cat("\nAjustando modelos...\n")
    
    # 1. ARIMA
    if(verbose) cat("  - ARIMA (sin estacionalidad)...\n")
    modelo_arima <- auto.arima(ts_data, seasonal = FALSE, stepwise = FALSE, 
                               approximation = FALSE, ic = "aicc", trace = FALSE)
    forecast_arima <- forecast(modelo_arima, h = 1)
    
    # 2. SARIMA
    if(verbose) cat("  - SARIMA (con estacionalidad)...\n")
    modelo_sarima <- auto.arima(ts_data, seasonal = TRUE, stepwise = FALSE, 
                                approximation = FALSE, ic = "aicc", trace = FALSE)
    forecast_sarima <- forecast(modelo_sarima, h = 1)
    
    # 3. ARIMAX
    if(verbose) cat("  - ARIMAX (con variables exógenas)...\n")
    modelo_arimax <- auto.arima(ts_data, xreg = xreg_matrix, seasonal = TRUE,
                                stepwise = FALSE, approximation = FALSE, 
                                ic = "aicc", trace = FALSE)
    
    # Pronosticar variables exógenas
    forecast_tc <- forecast(auto.arima(exog_tc, trace = FALSE), h = 1)
    tc_var_esperada <- (forecast_tc$mean[1] / tail(exog_tc, 1) - 1) * 100
    forecast_tiie <- forecast(auto.arima(exog_tiie, trace = FALSE), h = 1)
    xreg_future <- matrix(c(forecast_tc$mean[1], tc_var_esperada, forecast_tiie$mean[1]), nrow = 1)
    colnames(xreg_future) <- c("tc", "tc_var", "tiie")
    
    forecast_arimax <- forecast(modelo_arimax, xreg = xreg_future, h = 1)
    
    # 4. VAR
    if(verbose) cat("  - VAR (vectores autorregresivos)...\n")
    var_select <- VARselect(var_data, lag.max = 12, type = "const")
    orden_var <- var_select$selection["AIC(n)"]
    modelo_var <- VAR(var_data, p = orden_var, type = "const")
    forecast_var <- predict(modelo_var, n.ahead = 1)
    
    # EVALUACIÓN DE PRECISIÓN (últimos 12 meses)
    
    if(verbose) cat("\nEvaluando precisión histórica...\n")
    
    n_test <- 12
    n_train <- length(ts_data) - n_test
    
    if(n_train < 24) {
      warning("Pocos datos para validación confiable")
      # Usar valores por defecto
      rmses <- c(0.5, 0.5, 0.5, 0.5)
    } else {
      ts_train <- window(ts_data, end = time(ts_data)[n_train])
      ts_test <- window(ts_data, start = time(ts_data)[n_train + 1])
      
      xreg_train <- xreg_matrix[1:n_train, ]
      xreg_test <- xreg_matrix[(n_train + 1):(n_train + n_test), ]
      
      var_train <- window(var_data, end = time(var_data)[n_train])
      
      # Ajustar modelos en training
      m1 <- auto.arima(ts_train, seasonal = FALSE, trace = FALSE)
      m2 <- auto.arima(ts_train, seasonal = TRUE, trace = FALSE)
      m3 <- auto.arima(ts_train, xreg = xreg_train, seasonal = TRUE, trace = FALSE)
      
      # Pronosticar exógenas para ARIMAX
      xreg_forecast_matrix <- matrix(NA, nrow = n_test, ncol = 3)
      for(i in 1:n_test) {
        f_tc <- forecast(auto.arima(window(exog_tc, end = time(exog_tc)[n_train + i - 1]), trace = FALSE), h = 1)
        if(i == 1) {
          tc_anterior <- tail(window(exog_tc, end = time(exog_tc)[n_train]), 1)
        } else {
          tc_anterior <- xreg_forecast_matrix[i-1, 1]
        }
        tc_var_esp <- (f_tc$mean[1] / tc_anterior - 1) * 100
        f_tiie <- forecast(auto.arima(window(exog_tiie, end = time(exog_tiie)[n_train + i - 1]), trace = FALSE), h = 1)
        xreg_forecast_matrix[i, ] <- c(f_tc$mean[1], tc_var_esp, f_tiie$mean[1])
      }
      colnames(xreg_forecast_matrix) <- c("tc", "tc_var", "tiie")
      
      m4 <- VAR(var_train, p = orden_var, type = "const")
      
      # Pronósticos
      f1 <- forecast(m1, h = n_test)
      f2 <- forecast(m2, h = n_test)
      f3 <- forecast(m3, xreg = xreg_forecast_matrix, h = n_test)
      f4 <- predict(m4, n.ahead = n_test)
      
      # Calcular RMSE
      rmse1 <- accuracy(f1, ts_test)[2, "RMSE"]
      rmse2 <- accuracy(f2, ts_test)[2, "RMSE"]
      rmse3 <- accuracy(f3, ts_test)[2, "RMSE"]
      
      var_forecast_vals <- f4$fcst$valor[, "fcst"]
      rmse4 <- sqrt(mean((ts_test - var_forecast_vals)^2))
      
      rmses <- c(rmse1, rmse2, rmse3, rmse4)
      
      if(verbose) {
        cat("  RMSE - ARIMA:", round(rmse1, 4), "\n")
        cat("  RMSE - SARIMA:", round(rmse2, 4), "\n")
        cat("  RMSE - ARIMAX:", round(rmse3, 4), "\n")
        cat("  RMSE - VAR:", round(rmse4, 4), "\n")
      }
    }
    

    # PRONÓSTICO COMBINADO
    
    # Pesos inversamente proporcionales al RMSE
    pesos <- (1/rmses) / sum(1/rmses)
    
    pronostico_combinado <- sum(c(
      forecast_arima$mean[1],
      forecast_sarima$mean[1],
      forecast_arimax$mean[1],
      forecast_var$fcst$valor[1, "fcst"]
    ) * pesos)
    
    # =========================================================================
    # RESULTADOS
    # =========================================================================
    
    resultados <- data.frame(
      Serie = serie_id,
      Componente = nombre_componente,
      Modelo = c("ARIMA", "SARIMA", "ARIMAX", "VAR", "COMBINADO"),
      Pronostico_Oct2024 = c(
        forecast_arima$mean[1],
        forecast_sarima$mean[1],
        forecast_arimax$mean[1],
        forecast_var$fcst$valor[1, "fcst"],
        pronostico_combinado
      ),
      RMSE_Historico = c(rmses, NA),
      Peso = c(pesos, NA),
      IC_Lower_80 = c(
        forecast_arima$lower[1,1],
        forecast_sarima$lower[1,1],
        forecast_arimax$lower[1,1],
        forecast_var$fcst$valor[1, "lower"],
        NA
      ),
      IC_Upper_80 = c(
        forecast_arima$upper[1,1],
        forecast_sarima$upper[1,1],
        forecast_arimax$upper[1,1],
        forecast_var$fcst$valor[1, "upper"],
        NA
      )
    )
    
    if(verbose) {
      cat("\n--- RESULTADOS PARA", nombre_componente, "---\n")
      print(resultados[, c("Modelo", "Pronostico_Oct2024", "RMSE_Historico")])
      cat("\nPronóstico combinado:", round(pronostico_combinado, 4), "\n")
    }
    
    return(list(
      resultados = resultados,
      modelos = list(
        arima = modelo_arima,
        sarima = modelo_sarima,
        arimax = modelo_arimax,
        var = modelo_var
      ),
      pronosticos = list(
        arima = forecast_arima,
        sarima = forecast_sarima,
        arimax = forecast_arimax,
        var = forecast_var
      ),
      datos = datos_completos
    ))
    
  }, error = function(e) {
    cat("\nERROR procesando", nombre_componente, ":", e$message, "\n")
    return(NULL)
  })
}


# PROCESAR TODOS LOS COMPONENTES


cat("\n\n")
cat("PROCESANDO TODOS LOS COMPONENTES\n")

resultados_todos <- list()

for(serie_id in names(componentes)) {
  nombre <- componentes[[serie_id]]
  resultado <- pronosticar_componente(serie_id, nombre, tc, tiie, verbose = TRUE)
  
  if(!is.null(resultado)) {
    resultados_todos[[serie_id]] <- resultado
  }
  
  Sys.sleep(0.5)  # Pausa para no saturar la API
}

# CONSOLIDAR RESULTADOS

cat("\n\n")
cat("CONSOLIDANDO RESULTADOS\n")

# Combinar todos los data frames de resultados
df_consolidado <- bind_rows(lapply(resultados_todos, function(x) x$resultados))

# Guardar resultados consolidados
write.csv(df_consolidado, "pronosticos_consolidados_octubre2024.csv", row.names = FALSE)
cat("\nResultados consolidados guardados en: pronosticos_consolidados_octubre2024.csv\n")

# Tabla resumen por componente (solo pronóstico combinado)
resumen_componentes <- df_consolidado %>%
  dplyr::filter(Modelo == "COMBINADO") %>%
  dplyr::select(Componente, Pronostico_Oct2024)

cat("\n=== RESUMEN: PRONÓSTICOS COMBINADOS POR COMPONENTE ===\n")
print(resumen_componentes)

# Guardar resumen
write.csv(resumen_componentes, "resumen_pronosticos_octubre2024.csv", row.names = FALSE)
cat("\nResumen guardado en: resumen_pronosticos_octubre2024.csv\n")

# VISUALIZACIÓN COMPARATIVA
cat("\nGenerando gráficos comparativos...\n")

# Gráfico de pronósticos por modelo
p1 <- ggplot(df_consolidado %>% dplyr::filter(Modelo != "COMBINADO"), 
             aes(x = Componente, y = Pronostico_Oct2024, fill = Modelo)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Pronósticos por Componente y Modelo",
       subtitle = "Octubre 2024",
       x = "Componente", y = "Pronóstico") +
  scale_fill_brewer(palette = "Set2")

print(p1)

# Gráfico de pronósticos combinados
p2 <- ggplot(resumen_componentes, 
             aes(x = reorder(Componente, Pronostico_Oct2024), 
                 y = Pronostico_Oct2024)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = round(Pronostico_Oct2024, 2)), 
            hjust = -0.2, size = 3.5) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Pronósticos Combinados por Componente",
       subtitle = "Octubre 2024",
       x = "Componente", y = "Pronóstico")

print(p2)

# Guardar gráficos
ggsave("comparacion_modelos.png", p1, width = 10, height = 6)
ggsave("pronosticos_combinados.png", p2, width = 10, height = 6)

cat("\nGráficos guardados:\n")
cat("  - comparacion_modelos.png\n")
cat("  - pronosticos_combinados.png\n")

# CÁLCULO DE INFLACIÓN TOTAL (REVISAR!!)
# ==============================================================================

# inflacion_total_pronostico <- sum(resumen_componentes$Pronostico_Oct2024)
# cat("\n=== INFLACIÓN TOTAL PROYECTADA ===\n")
# cat("Suma de componentes:", round(inflacion_total_pronostico, 4), "\n")

cat("\n")
cat("PROCESO COMPLETADO EXITOSAMENTE\n")
cat("\nArchivos generados:\n")
cat("  1. pronosticos_consolidados_octubre2024.csv\n")
cat("  2. resumen_pronosticos_octubre2024.csv\n")
cat("  3. comparacion_modelos.png\n")
cat("  4. pronosticos_combinados.png\n")
cat("\n")