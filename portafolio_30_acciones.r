# ==============================================================================
# Portafolio de N acciones: estadísticas, portafolio óptimo y frontera eficiente
#
# Las empresas se leen de un Excel externo (columnas: Empresa | Ticker).
# Los precios se descargan de Yahoo Finance con quantmod.
#
# Paquetes: install.packages(c("quantmod", "readxl", "quadprog", "ggplot2", "openxlsx"))
#
# PARA CAMBIAR DE EMPRESAS, EDITA EL EXCEL. PARA CAMBIAR FECHAS O LA TASA,
# EDITA SOLO LA SECCIÓN 0.
# ==============================================================================

library(quantmod)
library(readxl)
library(quadprog)
library(ggplot2)
library(openxlsx)

# ------------------------------------------------------------------------------
# 0. PARÁMETROS  <- lo único que se edita en el código
# ------------------------------------------------------------------------------
archivo_empresas <- "empresas.xlsx"   # columnas: Empresa | Ticker (símbolo de Yahoo)

primer_mes <- "2021-12"   # primer rendimiento mensual
ultimo_mes <- "2026-11"   # último mes COMPLETO (no incluir el mes en curso)

rlr_anual        <- 0.0417  # tasa libre de riesgo anual
puntos_frontera  <- 40      # número de puntos de la frontera eficiente
peso_minimo_mostrar <- 0.0001  # en la tabla de pesos se ocultan los pesos menores

archivo_salida  <- "resultados_portafolio_30_empresas.xlsx"
archivo_grafico <- "frontera_n_acciones.png"

# ------------------------------------------------------------------------------
# A partir de aquí no hace falta tocar nada
# ------------------------------------------------------------------------------
rlr_mensual <- rlr_anual / 12

# Excel usa VAR.P y COVARIANCE.P (poblacionales). var() y cov() de R son
# muestrales (dividen para n-1), así que definimos las versiones poblacionales.
var_p <- function(x) mean((x - mean(x))^2)
cov_p_matriz <- function(R) cov(R) * (nrow(R) - 1) / nrow(R)

# ------------------------------------------------------------------------------
# 1. Leer la lista de empresas
# ------------------------------------------------------------------------------
empresas <- as.data.frame(read_excel(archivo_empresas))
names(empresas)[1:2] <- c("Empresa", "Ticker")
empresas$Empresa <- trimws(empresas$Empresa)
empresas$Ticker  <- toupper(trimws(empresas$Ticker))
empresas <- empresas[!is.na(empresas$Ticker) & empresas$Ticker != "", ]
empresas <- empresas[!duplicated(empresas$Ticker), ]
cat("Empresas en el archivo:", nrow(empresas), "\n")

# ------------------------------------------------------------------------------
# 2. Descargar rendimientos mensuales
# ------------------------------------------------------------------------------
desde <- seq(as.Date(paste0(primer_mes, "-01")), by = "-1 month", length.out = 2)[2]
hasta <- seq(as.Date(paste0(ultimo_mes, "-01")), by = "1 month",  length.out = 2)[2]

rendimientos_mensuales <- function(ticker) {
  diario  <- getSymbols(ticker, src = "yahoo", from = desde, to = hasta,
                        auto.assign = FALSE)
  # Precios diarios -> mensuales (fecha = primer día del mes, como en investing.com)
  mensual <- to.monthly(diario, indexAt = "firstof", name = ticker)
  # Cierre sin ajustar por dividendos y cambio porcentual simple
  r <- ROC(Cl(mensual), type = "discrete")
  colnames(r) <- ticker
  r
}

# Descarga una por una; si un ticker falla, se avisa y se sigue con los demás
lista <- list()
for (tk in empresas$Ticker) {
  r <- tryCatch(rendimientos_mensuales(tk), error = function(e) {
    message("  No se pudo descargar ", tk, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) lista[[tk]] <- r
  Sys.sleep(0.3)   # pausa corta para no saturar a Yahoo
}

rend <- do.call(merge, lista)
# merge() "limpia" los nombres de columnas (2222.SR -> X2222.SR, BRK-B -> BRK.B),
# lo que rompía el cruce con los nombres de las empresas. Restauramos los tickers.
colnames(rend) <- names(lista)
rend <- rend[paste0(primer_mes, "/", ultimo_mes)]

# Se excluyen empresas sin historia completa en el periodo (p. ej. IPO reciente),
# porque la covarianza necesita los mismos meses para todas.
incompletas <- colnames(rend)[colSums(is.na(rend)) > 0]
if (length(incompletas) > 0) {
  message("Se excluyen por no tener datos en todos los meses: ",
          paste(incompletas, collapse = ", "))
  rend <- rend[, setdiff(colnames(rend), incompletas)]
}
stopifnot(ncol(rend) >= 2)

tickers  <- colnames(rend)
nombres  <- empresas$Empresa[match(tickers, empresas$Ticker)]
R        <- coredata(rend)
colnames(R) <- nombres
n_meses  <- nrow(R)
n_activos <- ncol(R)

datos <- data.frame(Fecha = index(rend), R, check.names = FALSE)
cat("Meses:", n_meses, "(", format(min(datos$Fecha), "%m/%Y"), "a",
    format(max(datos$Fecha), "%m/%Y"), ") | Empresas usadas:", n_activos, "\n")
if (n_activos >= n_meses)
  warning("Hay más empresas que meses: la matriz de covarianzas es poco confiable.")

# ------------------------------------------------------------------------------
# 3. Estadísticas por empresa (una fila por empresa)
# ------------------------------------------------------------------------------
estadisticas <- data.frame(
  Empresa                 = nombres,
  Ticker                  = tickers,
  "Rendimiento mensual"   = apply(R, 2, mean),
  "K (anual)"             = apply(R, 2, mean) * 12,
  "Varianza mensual"      = apply(R, 2, var_p),
  "Varianza anual"        = apply(R, 2, var_p) * 12,
  "Desviación mensual"    = sqrt(apply(R, 2, var_p)),
  "Desviación anual"      = sqrt(apply(R, 2, var_p) * 12),
  "Coef. de variación"    = sqrt(apply(R, 2, var_p) * 12) / (apply(R, 2, mean) * 12),
  "Máximo"                = apply(R, 2, max),
  "Mínimo"                = apply(R, 2, min),
  "Intervalo"             = apply(R, 2, max) - apply(R, 2, min),
  "Sharpe individual"     = (apply(R, 2, mean) - rlr_mensual) / sqrt(apply(R, 2, var_p)),
  check.names = FALSE, row.names = NULL
)

mu    <- apply(R, 2, mean)        # rendimientos mensuales
Sigma <- cov_p_matriz(R)          # matriz de covarianzas (poblacional)
Corr  <- cor(R)

# ------------------------------------------------------------------------------
# 4. "Solver": optimización con programación cuadrática (quadprog)
#    Restricciones en todos los casos: pesos >= 0 y suman 100% (sin ventas en corto)
# ------------------------------------------------------------------------------
# Un ajuste mínimo en la diagonal evita errores numéricos si Sigma es casi singular
Sigma_qp <- Sigma + diag(1e-10, n_activos)
cero <- rep(0, n_activos)

medidas_portafolio <- function(w) {
  k  <- sum(w * mu)
  sd <- sqrt(as.numeric(t(w) %*% Sigma %*% w))
  c(rendimiento = k, varianza = sd^2, desviacion = sd, sharpe = (k - rlr_mensual) / sd)
}

# 4.1 Portafolio de MÍNIMA VARIANZA: min w'Σw  s.a. sum(w) = 1, w >= 0
w_minvar <- solve.QP(Dmat = 2 * Sigma_qp, dvec = cero,
                     Amat = cbind(1, diag(n_activos)),
                     bvec = c(1, cero), meq = 1)$solution

# 4.2 Portafolio de MÁXIMO SHARPE (tangente)
# Truco estándar: min y'Σy  s.a. (mu - rlr)'y = 1, y >= 0  y luego w = y / sum(y)
if (any(mu > rlr_mensual)) {
  y <- solve.QP(Dmat = 2 * Sigma_qp, dvec = cero,
                Amat = cbind(mu - rlr_mensual, diag(n_activos)),
                bvec = c(1, cero), meq = 1)$solution
  w_sharpe <- y / sum(y)
} else {
  warning("Ninguna empresa rinde más que la tasa libre de riesgo; se usa mínima varianza.")
  w_sharpe <- w_minvar
}

limpiar <- function(w) { w[w < 1e-8] <- 0; w / sum(w) }
w_minvar <- limpiar(w_minvar)
w_sharpe <- limpiar(w_sharpe)

m_sharpe <- medidas_portafolio(w_sharpe)
m_minvar <- medidas_portafolio(w_minvar)
sharpe   <- m_sharpe[["sharpe"]]

pesos <- data.frame(
  Empresa = nombres, Ticker = tickers,
  "Peso (máximo Sharpe)"   = w_sharpe,
  "Peso (mínima varianza)" = w_minvar,
  check.names = FALSE, row.names = NULL
)
pesos <- pesos[order(-pesos$`Peso (máximo Sharpe)`, -pesos$`Peso (mínima varianza)`), ]
pesos_mostrar <- pesos[pesos$`Peso (máximo Sharpe)` >= peso_minimo_mostrar |
                       pesos$`Peso (mínima varianza)` >= peso_minimo_mostrar, ]

resumen_portafolios <- data.frame(
  Medida = c("Rendimiento mensual (Kp)", "K anual", "Varianza mensual",
             "Desviación mensual", "Desviación anual", "Índice de Sharpe (mensual)",
             "Tasa libre de riesgo (anual)", "Tasa libre de riesgo (mensual)",
             "Número de empresas con peso > 0"),
  "Máximo Sharpe" = c(m_sharpe[["rendimiento"]], m_sharpe[["rendimiento"]] * 12,
                      m_sharpe[["varianza"]], m_sharpe[["desviacion"]],
                      m_sharpe[["desviacion"]] * sqrt(12), m_sharpe[["sharpe"]],
                      rlr_anual, rlr_mensual, sum(w_sharpe > 0)),
  "Mínima varianza" = c(m_minvar[["rendimiento"]], m_minvar[["rendimiento"]] * 12,
                        m_minvar[["varianza"]], m_minvar[["desviacion"]],
                        m_minvar[["desviacion"]] * sqrt(12), m_minvar[["sharpe"]],
                        rlr_anual, rlr_mensual, sum(w_minvar > 0)),
  check.names = FALSE
)

# ------------------------------------------------------------------------------
# 5. Frontera eficiente: mínima varianza para cada rendimiento objetivo
#    min w'Σw  s.a. sum(w) = 1, mu'w = objetivo, w >= 0
# ------------------------------------------------------------------------------
objetivos <- seq(m_minvar[["rendimiento"]], max(mu), length.out = puntos_frontera)

frontera_pesos <- t(sapply(objetivos, function(obj) {
  sol <- tryCatch(
    solve.QP(Dmat = 2 * Sigma_qp, dvec = cero,
             Amat = cbind(1, mu, diag(n_activos)),
             bvec = c(1, obj, cero), meq = 2)$solution,
    error = function(e) rep(NA, n_activos))
  limpiar(pmax(sol, 0))
}))
colnames(frontera_pesos) <- paste("%", nombres)

frontera <- data.frame(
  N = seq_along(objetivos),
  "K portafolio (Y)" = as.numeric(frontera_pesos %*% mu),
  check.names = FALSE
)
frontera$Varianza <- apply(frontera_pesos, 1, function(w) as.numeric(t(w) %*% Sigma %*% w))
frontera$`Desviación (X)` <- sqrt(frontera$Varianza)
frontera$Sharpe <- (frontera$`K portafolio (Y)` - rlr_mensual) / frontera$`Desviación (X)`
frontera <- data.frame(frontera, frontera_pesos, check.names = FALSE)
frontera <- frontera[complete.cases(frontera), ]

# Recta del riesgo: Rendimiento = Rlr + Sharpe * Desviación
x_max <- max(estadisticas$`Desviación mensual`) * 1.05
recta_riesgo <- data.frame(
  `Desviación (X)`  = seq(0, x_max, length.out = 20),
  check.names = FALSE
)
recta_riesgo$`Rendimiento (Y)` <- rlr_mensual + sharpe * recta_riesgo$`Desviación (X)`

# ------------------------------------------------------------------------------
# 6. Gráfico
# ------------------------------------------------------------------------------
puntos_especiales <- data.frame(
  x = c(m_sharpe[["desviacion"]], m_minvar[["desviacion"]]),
  y = c(m_sharpe[["rendimiento"]], m_minvar[["rendimiento"]]),
  tipo = c("Máximo Sharpe", "Mínima varianza")
)

grafico <- ggplot() +
  geom_line(data = recta_riesgo,
            aes(x = `Desviación (X)`, y = `Rendimiento (Y)`, colour = "Recta del riesgo"),
            linewidth = 0.8) +
  geom_path(data = frontera,
            aes(x = `Desviación (X)`, y = `K portafolio (Y)`, colour = "Frontera eficiente"),
            linewidth = 1) +
  geom_point(data = estadisticas,
             aes(x = `Desviación mensual`, y = `Rendimiento mensual`, colour = "Empresas"),
             size = 2) +
  geom_text(data = estadisticas,
            aes(x = `Desviación mensual`, y = `Rendimiento mensual`, label = Ticker),
            size = 3, vjust = -0.8, check_overlap = TRUE) +
  geom_point(data = puntos_especiales, aes(x = x, y = y, colour = tipo), size = 4) +
  scale_colour_manual(values = c("Frontera eficiente" = "#1f77b4",
                                 "Recta del riesgo"   = "#7f7f7f",
                                 "Empresas"           = "#2ca02c",
                                 "Máximo Sharpe"      = "#d62728",
                                 "Mínima varianza"    = "#ff7f0e")) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  # Limita el eje Y al rango de las empresas para que la recta no aplaste el gráfico
  coord_cartesian(ylim = c(min(0, min(mu)), max(mu) * 1.15)) +
  labs(title = sprintf("Frontera eficiente: %d empresas", n_activos),
       subtitle = sprintf("Máximo Sharpe = %.4f  |  Kp = %.2f%% mensual  |  Desviación = %.2f%%",
                          sharpe, m_sharpe[["rendimiento"]] * 100, m_sharpe[["desviacion"]] * 100),
       x = "Desviación estándar mensual (riesgo)", y = "Rendimiento mensual", colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(grafico)
ggsave(archivo_grafico, grafico, width = 10, height = 6, dpi = 150)

# ------------------------------------------------------------------------------
# 7. Consola
# ------------------------------------------------------------------------------
cat("\n=== Estadísticas por empresa ===\n"); print(estadisticas[, 1:8], digits = 4)
cat("\n=== Pesos óptimos ===\n");          print(pesos_mostrar, digits = 4, row.names = FALSE)
cat("\n=== Portafolios ===\n");             print(resumen_portafolios, digits = 4)

# ------------------------------------------------------------------------------
# 8. Exportar a Excel
# ------------------------------------------------------------------------------
wb <- createWorkbook()
titulo <- createStyle(textDecoration = "bold", fontSize = 12)
encab  <- createStyle(textDecoration = "bold", border = "bottom")
pct    <- createStyle(numFmt = "0.00%")
dec4   <- createStyle(numFmt = "0.0000")
dec6   <- createStyle(numFmt = "0.000000")

escribir <- function(hoja, df, fila, col, nombre) {
  writeData(wb, hoja, nombre, startRow = fila, startCol = col)
  addStyle(wb, hoja, titulo, rows = fila, cols = col)
  writeData(wb, hoja, df, startRow = fila + 1, startCol = col, headerStyle = encab)
  invisible(fila + nrow(df) + 3)
}
estilo <- function(hoja, estilo, filas, cols)
  addStyle(wb, hoja, estilo, rows = filas, cols = cols, gridExpand = TRUE, stack = TRUE)

# Datos
addWorksheet(wb, "Datos")
writeData(wb, "Datos", datos, headerStyle = encab)
estilo("Datos", pct, 2:(n_meses + 1), 2:(n_activos + 1))
setColWidths(wb, "Datos", 1:(n_activos + 1), widths = 12)

# Estadísticas
addWorksheet(wb, "Estadísticas")
escribir("Estadísticas", estadisticas, 1, 1, "Estadísticas por empresa (mensuales y anuales)")
estilo("Estadísticas", dec4, 3:(n_activos + 2), 3:ncol(estadisticas))
setColWidths(wb, "Estadísticas", 1:ncol(estadisticas), widths = c(22, 9, rep(13, ncol(estadisticas) - 2)))

# Covarianzas y correlaciones
addWorksheet(wb, "Covarianzas")
f <- escribir("Covarianzas", data.frame(Empresa = nombres, Sigma, check.names = FALSE),
              1, 1, "Matriz de covarianzas (poblacional, mensual)")
estilo("Covarianzas", dec6, 3:(n_activos + 2), 2:(n_activos + 1))
escribir("Covarianzas", data.frame(Empresa = nombres, Corr, check.names = FALSE),
         f, 1, "Matriz de correlaciones")
estilo("Covarianzas", dec4, (f + 2):(f + n_activos + 1), 2:(n_activos + 1))
setColWidths(wb, "Covarianzas", 1:(n_activos + 1), widths = c(22, rep(12, n_activos)))

# Portafolio óptimo
addWorksheet(wb, "Portafolio")
f <- escribir("Portafolio", resumen_portafolios, 1, 1, "Portafolios óptimos (Solver con quadprog)")
estilo("Portafolio", dec4, 3:10, 2:3)
estilo("Portafolio", pct, c(3, 4, 6, 7, 9, 10), 2:3)
escribir("Portafolio", pesos_mostrar, f, 1, "Pesos (solo empresas con peso > 0)")
estilo("Portafolio", pct, (f + 2):(f + nrow(pesos_mostrar) + 1), 3:4)
setColWidths(wb, "Portafolio", 1:4, widths = c(34, 18, 20, 22))

# Frontera
addWorksheet(wb, "Frontera")
escribir("Frontera", frontera, 1, 1, "Frontera eficiente (mínima varianza para cada rendimiento)")
estilo("Frontera", dec4, 3:(nrow(frontera) + 2), 2:5)
estilo("Frontera", pct, 3:(nrow(frontera) + 2), 6:ncol(frontera))
escribir("Frontera", recta_riesgo, nrow(frontera) + 5, 1, "Recta del riesgo: Rlr + Sharpe * X")
estilo("Frontera", dec4, (nrow(frontera) + 7):(nrow(frontera) + 26), 1:2)
setColWidths(wb, "Frontera", 1:ncol(frontera), widths = 14)

# Gráfico
addWorksheet(wb, "Gráfico")
insertImage(wb, "Gráfico", archivo_grafico, startRow = 1, startCol = 1,
            width = 10, height = 6, units = "in")

saveWorkbook(wb, archivo_salida, overwrite = TRUE)
cat("\nArchivos generados:", archivo_salida, "y", archivo_grafico, "\n")