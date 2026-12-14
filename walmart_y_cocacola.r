# ==============================================================================
# Portafolio de DOS acciones: estadísticas, portafolio y frontera eficiente
# Datos descargados de Yahoo Finance con quantmod.
#
# Paquetes: install.packages(c("quantmod", "ggplot2", "openxlsx"))
#
# PARA CAMBIAR DE EMPRESAS, SOLO EDITA LA SECCIÓN 0.
# ==============================================================================

library(quantmod)
library(ggplot2)
library(openxlsx)

# ------------------------------------------------------------------------------
# 0. PARÁMETROS  <- lo único que se edita
# ------------------------------------------------------------------------------
# Nombre que quieres ver en las tablas = símbolo en Yahoo Finance (exactamente 2)
activos <- c("Walmart" = "WMT", "Coca Cola" = "KO")
# Otros ejemplos: c("Tesla" = "TSLA", "Nvidia" = "NVDA")

primer_mes <- "2021-12"   # primer rendimiento mensual
ultimo_mes <- "2026-11"   # último mes COMPLETO (no incluir el mes en curso)

optimizar_pesos <- TRUE                  # TRUE = calcula los pesos que maximizan
                                         #        el Sharpe (como Solver)
pesos      <- c(0.5, 0.5)                # solo se usan si optimizar_pesos = FALSE
rlr_anual  <- 0.0417                     # tasa libre de riesgo anual
paso_pesos <- 0.05                       # paso de la frontera (0%, 5%, ..., 100%)
x_cml      <- seq(0, 0.26, by = 0.02)    # eje X de la recta del riesgo

# ------------------------------------------------------------------------------
# A partir de aquí no hace falta tocar nada
# ------------------------------------------------------------------------------
stopifnot(length(activos) == 2, length(pesos) == 2)
n1 <- names(activos)[1]
n2 <- names(activos)[2]
archivo_salida <- paste0("portafolio_", activos[1], "_", activos[2], ".xlsx")
archivo_grafico <- paste0("frontera_", activos[1], "_", activos[2], ".png")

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

rend <- merge(rendimientos_mensuales(activos[[1]]),
              rendimientos_mensuales(activos[[2]]))
rend <- na.omit(rend[paste0(primer_mes, "/", ultimo_mes)])

datos <- data.frame(fecha = index(rend),
                    as.numeric(rend[, 1]),
                    as.numeric(rend[, 2]))
names(datos) <- c("Fecha", n1, n2)
r1 <- datos[[n1]]
r2 <- datos[[n2]]

cat("Meses descargados:", nrow(datos),
    "(", format(min(datos$Fecha), "%m/%Y"), "a", format(max(datos$Fecha), "%m/%Y"), ")\n")

# ------------------------------------------------------------------------------
# 2. Estadísticas mensuales y anuales de cada acción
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

est1 <- estadisticas(r1)
est2 <- estadisticas(r2)

resumen <- data.frame(Medida = names(est1), unname(est1), unname(est2))
names(resumen) <- c("Medida", n1, n2)

# ------------------------------------------------------------------------------
# 3. Tabla del portafolio
# ------------------------------------------------------------------------------
k1   <- est1[["Rendimiento mensual"]]
k2   <- est2[["Rendimiento mensual"]]
var1 <- est1[["Varianza mensual"]]
var2 <- est2[["Varianza mensual"]]
covarianza <- cov_p(r1, r2)
rlr_mensual <- rlr_anual / 12

# Sharpe del portafolio en función del peso del activo 1 (el activo 2 lleva 1 - w)
sharpe_de <- function(w) {
  k  <- w * k1 + (1 - w) * k2
  sd <- sqrt(w^2 * var1 + (1 - w)^2 * var2 + 2 * w * (1 - w) * covarianza)
  (k - rlr_mensual) / sd
}

# "Solver": busca el peso entre 0% y 100% que maximiza el Sharpe.
# Restricciones equivalentes a las de Excel: pesos >= 0 y suman 100%.
if (optimizar_pesos) {
  opt <- optimize(sharpe_de, interval = c(0, 1), maximum = TRUE, tol = 1e-10)
  # optimize() busca en el interior; revisamos también los extremos (0% y 100%)
  candidatos <- c(opt$maximum, 0, 1)
  w_opt <- candidatos[which.max(sapply(candidatos, sharpe_de))]
  pesos <- c(w_opt, 1 - w_opt)
  cat(sprintf("\nPesos óptimos (máximo Sharpe): %.2f%% %s / %.2f%% %s\n",
              pesos[1] * 100, n1, pesos[2] * 100, n2))
}

kp          <- pesos[1] * k1 + pesos[2] * k2
varianza_port <- pesos[1]^2 * var1 + pesos[2]^2 * var2 + 2 * pesos[1] * pesos[2] * covarianza
desv_port     <- sqrt(varianza_port)
sharpe        <- (kp - rlr_mensual) / desv_port      # (Rp - Rlr) / DSp

portafolio <- data.frame(
  Portafolio  = c(n1, n2, "Total"),
  Peso        = c(pesos, sum(pesos)),
  Rendimiento = c(k1, k2, NA),
  Kp          = c(pesos[1] * k1, pesos[2] * k2, kp),
  Varianza    = c(var1, var2, NA),
  "Desviación" = c(sqrt(var1), sqrt(var2), NA),
  check.names = FALSE
)

portafolio_medidas <- data.frame(
  Medida = c("Covarianza", "Varianza del portafolio", "Desviación del portafolio",
             "Tasa libre de riesgo (anual)", "Tasa libre de riesgo (mensual)",
             "Índice de Sharpe"),
  Valor  = c(covarianza, varianza_port, desv_port, rlr_anual, rlr_mensual, sharpe)
)

# ------------------------------------------------------------------------------
# 4. Frontera eficiente
# ------------------------------------------------------------------------------
# 4.1 Parámetros
parametros_frontera <- data.frame(
  Medida = c(paste0("K (", n1, ")"), paste0("K (", n2, ")"), "Covarianza",
             paste("Varianza", n1), paste("Varianza", n2)),
  Valor  = c(k1, k2, covarianza, var1, var2)
)

# 4.2 Tabla de combinaciones (el peso del activo 1 va de 0% a 100%)
w1 <- seq(0, 1, by = paso_pesos)
w2 <- 1 - w1

frontera <- data.frame(N = seq_along(w1), w1, w2,
                       w1 * k1 + w2 * k2,
                       w1^2 * var1 + w2^2 * var2 + 2 * w1 * w2 * covarianza)
names(frontera) <- c("N", paste("%", n1), paste("%", n2), "K portafolio (Y)", "Varianza")
frontera$`Desviación (X)` <- sqrt(frontera$Varianza)

# 4.3 Recta del riesgo: Rendimiento = Rlr + Sharpe * Desviación
recta_riesgo <- data.frame(
  `Desviación (X)`  = x_cml,
  `Rendimiento (Y)` = rlr_mensual + sharpe * x_cml,
  check.names = FALSE
)

# 4.4 Punto del portafolio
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
  labs(title = paste0("Frontera eficiente: ", n1, " + ", n2),
       subtitle = sprintf("Portafolio: %.0f%% %s / %.0f%% %s  |  Sharpe = %.4f",
                          pesos[1] * 100, n1, pesos[2] * 100, n2, sharpe),
       x = "Desviación estándar mensual (riesgo)",
       y = "Rendimiento mensual",
       colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(grafico)
ggsave(archivo_grafico, grafico, width = 9, height = 5.5, dpi = 150)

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

# Hoja "Resumen" (estadísticas + portafolio)
addWorksheet(wb, "Resumen")
f <- escribir("Resumen", resumen, 1, 1, "Estadísticas por acción")
addStyle(wb, "Resumen", dec4, rows = 3:12, cols = 2:3, gridExpand = TRUE)
titulo_port <- if (optimizar_pesos) "Portafolio (pesos que maximizan el Sharpe)" else "Portafolio (pesos fijos)"
f2 <- escribir("Resumen", portafolio, f, 1, titulo_port)
addStyle(wb, "Resumen", dec4, rows = (f + 2):(f + 4), cols = 3:6, gridExpand = TRUE)
addStyle(wb, "Resumen", pct,  rows = (f + 2):(f + 4), cols = 2, gridExpand = TRUE)
escribir("Resumen", portafolio_medidas, f2, 1, "Medidas del portafolio")
addStyle(wb, "Resumen", dec4, rows = (f2 + 2):(f2 + 7), cols = 2, gridExpand = TRUE)
setColWidths(wb, "Resumen", 1:6, widths = c(46, 14, 14, 14, 14, 14))

# Hoja "Frontera"
addWorksheet(wb, "Frontera")
escribir("Frontera", frontera, 1, 1, paste("Combinaciones", n1, "/", n2))
addStyle(wb, "Frontera", pct,  rows = 3:(2 + nrow(frontera)), cols = 2:3, gridExpand = TRUE)
addStyle(wb, "Frontera", dec4, rows = 3:(2 + nrow(frontera)), cols = 4:6, gridExpand = TRUE)
escribir("Frontera", parametros_frontera, 1, 8, "Parámetros")
addStyle(wb, "Frontera", dec4, rows = 3:7, cols = 9, gridExpand = TRUE)
f3 <- escribir("Frontera", recta_riesgo, 10, 8, "Recta del riesgo: Rlr + Sharpe * X")
addStyle(wb, "Frontera", dec4, rows = 12:(11 + nrow(recta_riesgo)), cols = 8:9, gridExpand = TRUE)
escribir("Frontera", punto_portafolio, f3, 8, "Portafolio")
addStyle(wb, "Frontera", dec4, rows = f3 + 2, cols = 8:9, gridExpand = TRUE)
setColWidths(wb, "Frontera", 1:9, widths = c(6, 14, 14, 16, 12, 14, 3, 22, 16))
insertImage(wb, "Frontera", archivo_grafico,
            startRow = 1, startCol = 11, width = 9, height = 5.5, units = "in")

saveWorkbook(wb, archivo_salida, overwrite = TRUE)
cat("\nArchivos generados:", archivo_salida, "y", archivo_grafico, "\n")

