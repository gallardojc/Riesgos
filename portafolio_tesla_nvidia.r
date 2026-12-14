# ==============================================================================
# Portafolio TESLA + NVIDIA
# Réplica en R de las hojas "Hoja1" (sin NASDAQ ni beta) y "Frontera"
# del archivo Beta_NVIDIA_y_TESLA.xlsx, con datos descargados de Yahoo Finance
#
# Paquetes: install.packages(c("quantmod", "ggplot2", "openxlsx"))
# ==============================================================================

library(quantmod)
library(ggplot2)
library(openxlsx)
#install.packages("openxlsx")   # para mostrar porcentajes en el gráfico
# ------------------------------------------------------------------------------
# 0. Parámetros (los mismos valores que en el Excel)
# ------------------------------------------------------------------------------
tickers     <- c(tesla = "TSLA", nvidia = "NVDA")   # símbolos en Yahoo Finance
primer_mes  <- "2021-12"   # primer rendimiento mensual (como en el Excel)
ultimo_mes  <- "2026-11"   # último mes COMPLETO (no incluir el mes en curso)

archivo_salida  <- "resultados_portafolio_tesla_nvidia.xlsx"

pesos      <- c(TESLA = 0, NVIDIA = 1)   # Hoja1 G22:G23
rlr_anual  <- 0.0417                     # Hoja1 G28 (tasa libre de riesgo anual)
paso_pesos <- 0.05                       # Frontera columna B (0%, 5%, ..., 100%)
x_cml      <- seq(0, 0.26, by = 0.02)    # Frontera P10:P23 (eje X de la recta)

# Excel usa VAR.P y COVARIANCE.P (poblacionales). var() y cov() de R son
# muestrales (dividen para n-1), así que definimos las versiones poblacionales.
var_p <- function(x)    mean((x - mean(x))^2)
cov_p <- function(x, y) mean((x - mean(x)) * (y - mean(y)))

# ------------------------------------------------------------------------------
# 1. Datos: rendimientos mensuales desde Yahoo Finance
# ------------------------------------------------------------------------------
# Se descarga desde un mes antes de primer_mes, porque el rendimiento de cada mes
# necesita el cierre del mes anterior.
desde <- seq(as.Date(paste0(primer_mes, "-01")), by = "-1 month", length.out = 2)[2]
hasta <- seq(as.Date(paste0(ultimo_mes, "-01")), by = "1 month",  length.out = 2)[2]

rendimientos_mensuales <- function(ticker) {
  diario  <- getSymbols(ticker, src = "yahoo", from = desde, to = hasta,
                        auto.assign = FALSE)
  # Precios diarios -> mensuales (fecha = primer día del mes, como en investing.com)
  mensual <- to.monthly(diario, indexAt = "firstof", name = ticker)
  # Cierre sin ajustar por dividendos (igual que el "Change %" de investing.com)
  # y cambio porcentual simple: (P_t / P_t-1) - 1
  ROC(Cl(mensual), type = "discrete")
}

rend <- merge(rendimientos_mensuales(tickers[["tesla"]]),
              rendimientos_mensuales(tickers[["nvidia"]]))
rend <- na.omit(rend[paste0(primer_mes, "/", ultimo_mes)])

datos <- data.frame(
  fecha  = index(rend),
  tesla  = as.numeric(rend[, 1]),
  nvidia = as.numeric(rend[, 2])
)
cat("Meses descargados:", nrow(datos),
    "(", format(min(datos$fecha), "%m/%Y"), "a", format(max(datos$fecha), "%m/%Y"), ")\n")

# ------------------------------------------------------------------------------
# 2. Hoja1: estadísticas mensuales y anuales de cada acción (F2:I19)
# ------------------------------------------------------------------------------
estadisticas <- function(x) {
  k_mensual <- mean(x)
  var_mes   <- var_p(x)
  c(
    "Rendimiento mensual"     = k_mensual,
    "K (anual)"               = k_mensual * 12,
    "Varianza mensual"        = var_mes,
    "Varianza anual"          = var_mes * 12,
    "Desviación mensual"      = sqrt(var_mes),
    "Desviación anual"        = sqrt(var_mes * 12),
    "Coeficiente de variación (desv. anual / K anual)" = sqrt(var_mes * 12) / (k_mensual * 12),
    "Máximo"                  = max(x),
    "Mínimo"                  = min(x),
    "Intervalo"               = max(x) - min(x)
  )
}

est_tesla  <- estadisticas(datos$tesla)
est_nvidia <- estadisticas(datos$nvidia)

resumen <- data.frame(
  Medida = names(est_tesla),
  TESLA  = unname(est_tesla),
  NVIDIA = unname(est_nvidia),
  check.names = FALSE
)

# ------------------------------------------------------------------------------
# 3. Hoja1: tabla del portafolio (F21:K29)
# ------------------------------------------------------------------------------
k_tesla    <- est_tesla[["Rendimiento mensual"]]
k_nvidia   <- est_nvidia[["Rendimiento mensual"]]
var_tesla  <- est_tesla[["Varianza mensual"]]
var_nvidia <- est_nvidia[["Varianza mensual"]]
covarianza <- cov_p(datos$tesla, datos$nvidia)

portafolio <- data.frame(
  Portafolio  = c("TESLA", "NVIDIA", "Total"),
  Peso        = c(pesos[["TESLA"]], pesos[["NVIDIA"]], sum(pesos)),
  Rendimiento = c(k_tesla, k_nvidia, NA),
  Kp          = c(pesos[["TESLA"]] * k_tesla,
                  pesos[["NVIDIA"]] * k_nvidia,
                  pesos[["TESLA"]] * k_tesla + pesos[["NVIDIA"]] * k_nvidia),
  Varianza    = c(var_tesla, var_nvidia, NA),
  "Desviación" = c(sqrt(var_tesla), sqrt(var_nvidia), NA),
  check.names = FALSE
)

kp            <- portafolio$Kp[3]
varianza_port <- pesos[["TESLA"]]^2 * var_tesla +
                 pesos[["NVIDIA"]]^2 * var_nvidia +
                 2 * pesos[["TESLA"]] * pesos[["NVIDIA"]] * covarianza
desv_port     <- sqrt(varianza_port)
rlr_mensual   <- rlr_anual / 12
sharpe        <- (kp - rlr_mensual) / desv_port      # (Rp - Rlr) / DSp

portafolio_medidas <- data.frame(
  Medida = c("Covarianza", "Varianza del portafolio", "Desviación del portafolio",
             "Tasa libre de riesgo (anual)", "Tasa libre de riesgo (mensual)",
             "Índice de Sharpe"),
  Valor  = c(covarianza, varianza_port, desv_port, rlr_anual, rlr_mensual, sharpe)
)

# ------------------------------------------------------------------------------
# 4. Frontera eficiente (hoja "Frontera")
# ------------------------------------------------------------------------------
# 4.1 Parámetros (G3:H7)
parametros_frontera <- data.frame(
  Medida = c("K (Tesla)", "K (Nvidia)", "Covarianza", "Varianza T", "Varianza N"),
  Valor  = c(k_tesla, k_nvidia, covarianza, var_tesla, var_nvidia)
)

# 4.2 Tabla de combinaciones (A2:F23)
w_tesla <- seq(0, 1, by = paso_pesos)
w_nvidia <- 1 - w_tesla

frontera <- data.frame(
  N             = seq_along(w_tesla),
  `% Tesla`     = w_tesla,
  `% Nvidia`    = w_nvidia,
  `K portafolio (Y)` = w_tesla * k_tesla + w_nvidia * k_nvidia,
  Varianza      = w_tesla^2 * var_tesla + w_nvidia^2 * var_nvidia +
                  2 * w_tesla * w_nvidia * covarianza,
  check.names = FALSE
)
frontera$`Desviación (X)` <- sqrt(frontera$Varianza)

# 4.3 Recta del riesgo: Rendimiento = Rlr + Sharpe * Desviación (O2:Q23)
recta_riesgo <- data.frame(
  `Desviación (X)`  = x_cml,
  `Rendimiento (Y)` = rlr_mensual + sharpe * x_cml,
  check.names = FALSE
)

# 4.4 Punto del portafolio (J25:M26)
punto_portafolio <- data.frame(
  `Desviación (X)`  = desv_port,
  `Rendimiento (Y)` = kp,
  check.names = FALSE
)

# 4.5 Gráfico: frontera + recta del riesgo + portafolio
grafico <- ggplot() +
  geom_line(data = recta_riesgo,
            aes(x = `Desviación (X)`, y = `Rendimiento (Y)`, colour = "Recta del riesgo"),
            linewidth = 0.8) +
  geom_path(data = frontera,
            aes(x = `Desviación (X)`, y = `K portafolio (Y)`, colour = "Frontera eficiente"),
            linewidth = 0.8) +
  geom_point(data = frontera,
             aes(x = `Desviación (X)`, y = `K portafolio (Y)`, colour = "Frontera eficiente"),
             size = 2) +
  geom_point(data = punto_portafolio,
             aes(x = `Desviación (X)`, y = `Rendimiento (Y)`, colour = "Portafolio"),
             size = 4) +
  scale_colour_manual(values = c("Frontera eficiente" = "#1f77b4",
                                 "Recta del riesgo"   = "#7f7f7f",
                                 "Portafolio"         = "#d62728")) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Frontera eficiente: Tesla + Nvidia",
       x = "Desviación estándar mensual (riesgo)",
       y = "Rendimiento mensual",
       colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(grafico)
ggsave("frontera_eficiente.png", grafico, width = 9, height = 5.5, dpi = 150)

# ------------------------------------------------------------------------------
# 5. Mostrar resultados en consola
# ------------------------------------------------------------------------------
cat("\n=== Estadísticas por acción ===\n");  print(resumen, digits = 4)
cat("\n=== Portafolio ===\n");               print(portafolio, digits = 4)
print(portafolio_medidas, digits = 4)
cat("\n=== Frontera ===\n");                 print(frontera, digits = 4)
cat("\n=== Recta del riesgo ===\n");        print(recta_riesgo, digits = 4)

# ------------------------------------------------------------------------------
# 6. Exportar a Excel (tablas + gráfico)
# ------------------------------------------------------------------------------
wb <- createWorkbook()
titulo  <- createStyle(textDecoration = "bold", fontSize = 12)
pct     <- createStyle(numFmt = "0.00%")
dec4    <- createStyle(numFmt = "0.0000")

escribir <- function(hoja, df, fila, col, nombre) {
  writeData(wb, hoja, nombre, startRow = fila, startCol = col)
  addStyle(wb, hoja, titulo, rows = fila, cols = col)
  writeData(wb, hoja, df, startRow = fila + 1, startCol = col,
            headerStyle = createStyle(textDecoration = "bold", border = "bottom"))
  invisible(fila + nrow(df) + 3)   # siguiente fila libre
}

# Hoja "Datos"
addWorksheet(wb, "Datos")
writeData(wb, "Datos", datos)
addStyle(wb, "Datos", pct, rows = 2:(nrow(datos) + 1), cols = 2:3, gridExpand = TRUE)
setColWidths(wb, "Datos", 1:3, widths = 12)

# Hoja "Hoja1"
addWorksheet(wb, "Hoja1")
f <- escribir("Hoja1", resumen, 1, 1, "Estadísticas por acción")
addStyle(wb, "Hoja1", dec4, rows = 3:12, cols = 2:3, gridExpand = TRUE)
f2 <- escribir("Hoja1", portafolio, f, 1, "Portafolio")
addStyle(wb, "Hoja1", dec4, rows = (f + 2):(f + 4), cols = 2:6, gridExpand = TRUE)
escribir("Hoja1", portafolio_medidas, f2, 1, "Medidas del portafolio")
addStyle(wb, "Hoja1", dec4, rows = (f2 + 2):(f2 + 7), cols = 2, gridExpand = TRUE)
setColWidths(wb, "Hoja1", 1:6, widths = c(46, 14, 14, 14, 14, 14))

# Hoja "Frontera"
addWorksheet(wb, "Frontera")
escribir("Frontera", frontera, 1, 1, "Combinaciones Tesla / Nvidia")
addStyle(wb, "Frontera", pct,  rows = 3:23, cols = 2:3, gridExpand = TRUE)
addStyle(wb, "Frontera", dec4, rows = 3:23, cols = 4:6, gridExpand = TRUE)
escribir("Frontera", parametros_frontera, 1, 8, "Parámetros")
addStyle(wb, "Frontera", dec4, rows = 3:7, cols = 9, gridExpand = TRUE)
f3 <- escribir("Frontera", recta_riesgo, 10, 8, "Recta del riesgo: Rlr + Sharpe * X")
addStyle(wb, "Frontera", dec4, rows = 12:(11 + nrow(recta_riesgo)), cols = 8:9, gridExpand = TRUE)
escribir("Frontera", punto_portafolio, f3, 8, "Portafolio")
addStyle(wb, "Frontera", dec4, rows = f3 + 2, cols = 8:9, gridExpand = TRUE)
setColWidths(wb, "Frontera", 1:9, widths = c(6, 10, 10, 16, 12, 14, 3, 18, 16))
insertImage(wb, "Frontera", "frontera_eficiente.png",
            startRow = 1, startCol = 11, width = 9, height = 5.5, units = "in")

saveWorkbook(wb, archivo_salida, overwrite = TRUE)
cat("\nArchivo generado:", archivo_salida, "\n")
