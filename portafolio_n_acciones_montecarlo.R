# ==============================================================================
# Portafolio de N acciones: estadísticas, portafolio óptimo, frontera eficiente
# y simulaciones Monte Carlo (determinista, paramétrica e histórica)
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

archivo_salida  <- "resultados_portafolio_n.xlsx"
archivo_grafico <- "frontera_n_acciones.png"

# Monte Carlo (se simula el portafolio de MÁXIMO SHARPE)
inversion_inicial <- 50000   # monto invertido
meses_simulacion  <- 12      # horizonte de cada simulación
n_simulaciones    <- 10000   # número de escenarios (en clase se usan 1000)
semilla           <- 123     # para que los resultados se puedan repetir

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
# 7. Simulaciones Monte Carlo del portafolio de máximo Sharpe (12 meses)
#    Igual que la hoja "MonteCarlo" del Excel:
#      Valor mes t = Valor mes t-1 * (1 + rendimiento del mes t)
#      Rendimiento del año = (Valor final - Inversión) / Inversión
# ------------------------------------------------------------------------------
set.seed(semilla)
kp_mc  <- m_sharpe[["rendimiento"]]   # rendimiento mensual esperado del portafolio
sd_mc  <- m_sharpe[["desviacion"]]    # desviación mensual del portafolio
rp_hist <- as.numeric(R %*% w_sharpe) # rendimientos mensuales HISTÓRICOS del portafolio
meses   <- paste("Mes", seq_len(meses_simulacion))

# Matriz de valores (simulaciones x meses) a partir de una matriz de rendimientos
valores_desde <- function(rend) {
  v <- inversion_inicial * t(apply(1 + rend, 1, cumprod))
  if (meses_simulacion == 1) v <- t(v)
  v
}

# 7.1 DETERMINISTA: todos los meses rinden exactamente Kp (sin incertidumbre)
rend_det <- matrix(kp_mc, nrow = 1, ncol = meses_simulacion)
val_det  <- valores_desde(rend_det)

# 7.2 PARAMÉTRICA: cada mes ~ Normal(Kp, desviación)  (= RiskNormal / VoseNormal)
rend_par <- matrix(rnorm(n_simulaciones * meses_simulacion, kp_mc, sd_mc),
                   nrow = n_simulaciones)
val_par  <- valores_desde(rend_par)

# 7.3 HISTÓRICA (bootstrap): cada mes se toma al azar uno de los rendimientos
#     mensuales que el portafolio realmente tuvo (con reemplazo). No supone normalidad.
rend_his <- matrix(sample(rp_hist, n_simulaciones * meses_simulacion, replace = TRUE),
                   nrow = n_simulaciones)
val_his  <- valores_desde(rend_his)

# 7.4 Medidas de cada modelo: rendimientos (M) y riesgos (desviaciones)
rlr_12m <- (1 + rlr_mensual)^meses_simulacion - 1
medidas_mc <- function(rend, val) {
  vf <- val[, meses_simulacion]
  ra <- vf / inversion_inicial - 1
  sdv <- function(x) if (length(x) > 1) sd(x) else 0
  p <- quantile(vf, c(0.01, 0.05, 0.50, 0.95, 0.99), names = FALSE)
  c("Rendimiento mensual promedio (M)"         = mean(rend),
    "Desviación mensual (riesgo)"              = sdv(as.numeric(rend)),
    "Rendimiento anual promedio (M)"           = mean(ra),
    "Desviación del rendimiento anual (riesgo)" = sdv(ra),
    "Valor final promedio"                     = mean(vf),
    "Desviación del valor final"               = sdv(vf),
    "Valor final mínimo"                       = min(vf),
    "Percentil 1%"                             = p[1],
    "Percentil 5%"                             = p[2],
    "Mediana (50%)"                            = p[3],
    "Percentil 95%"                            = p[4],
    "Percentil 99%"                            = p[5],
    "Valor final máximo"                       = max(vf),
    "VaR 95% (inversión - percentil 5%)"       = inversion_inicial - p[2],
    "CVaR 95% (pérdida promedio del peor 5%)"  = inversion_inicial - mean(vf[vf <= p[2]]),
    "Probabilidad de perder dinero"            = mean(vf < inversion_inicial),
    "Probabilidad de superar la tasa libre de riesgo" = mean(ra > rlr_12m))
}

m_det <- medidas_mc(rend_det, val_det)
m_par <- medidas_mc(rend_par, val_par)
m_his <- medidas_mc(rend_his, val_his)

resumen_mc <- data.frame(Medida = names(m_det),
                         Determinista = unname(m_det),
                         "Paramétrica (Normal)" = unname(m_par),
                         "Histórica (bootstrap)" = unname(m_his),
                         check.names = FALSE)
es_pct_mc <- c(1:4, 16:17)   # filas que se muestran en porcentaje

# 7.5 Tabla determinista mes a mes (como "Analisis de frontera": Ganancia / Dinero)
tabla_det <- data.frame(Mes = meses,
                        Rendimiento = kp_mc,
                        Ganancia = val_det[1, ] - c(inversion_inicial, val_det[1, -meses_simulacion]),
                        Dinero = val_det[1, ])

# 7.6 Percentiles del valor por mes (para el gráfico de trayectorias)
pct_mes <- function(val, modelo) data.frame(
  Mes = seq_len(meses_simulacion), Modelo = modelo,
  P5  = apply(val, 2, quantile, 0.05), P50 = apply(val, 2, quantile, 0.50),
  P95 = apply(val, 2, quantile, 0.95), Media = colMeans(val))
trayectorias <- rbind(pct_mes(val_par, "Paramétrica"), pct_mes(val_his, "Histórica"))

# Resultados por simulación (para histogramas en Excel)
sims <- data.frame(Simulación = seq_len(n_simulaciones),
                   "Valor final paramétrica" = val_par[, meses_simulacion],
                   "Rend. anual paramétrica" = val_par[, meses_simulacion] / inversion_inicial - 1,
                   "Valor final histórica"   = val_his[, meses_simulacion],
                   "Rend. anual histórica"   = val_his[, meses_simulacion] / inversion_inicial - 1,
                   check.names = FALSE)

# 7.7 COMPARACIÓN: Paramétrica vs Determinista
comp <- data.frame(
  Medida = c("Valor final", "Rendimiento anual (M)", "Riesgo: desviación del rendimiento anual",
             "Riesgo: desviación mensual", "Mediana del valor final",
             "Percentil 5% del valor final", "Percentil 95% del valor final",
             "Probabilidad de perder dinero"),
  Determinista = c(m_det[["Valor final promedio"]], m_det[["Rendimiento anual promedio (M)"]],
                   0, 0, m_det[["Mediana (50%)"]], m_det[["Percentil 5%"]],
                   m_det[["Percentil 95%"]], m_det[["Probabilidad de perder dinero"]]),
  Paramétrica  = c(m_par[["Valor final promedio"]], m_par[["Rendimiento anual promedio (M)"]],
                   m_par[["Desviación del rendimiento anual (riesgo)"]],
                   m_par[["Desviación mensual (riesgo)"]], m_par[["Mediana (50%)"]],
                   m_par[["Percentil 5%"]], m_par[["Percentil 95%"]],
                   m_par[["Probabilidad de perder dinero"]]))
comp$Diferencia <- comp$Paramétrica - comp$Determinista
es_pct_comp <- c(2, 3, 4, 8)

conclusiones <- c(
  sprintf("El determinista supone que cada mes rinde exactamente %.2f%%: da un solo resultado (%s) y riesgo 0.",
          kp_mc * 100, format(round(m_det[["Valor final promedio"]]), big.mark = ",")),
  sprintf("La paramétrica da un PROMEDIO casi igual (%s), porque E[(1+r1)...(1+r12)] = (1+Kp)^12 cuando los meses son independientes.",
          format(round(m_par[["Valor final promedio"]]), big.mark = ",")),
  sprintf("Pero agrega el RIESGO: el 90%% de los escenarios termina entre %s y %s.",
          format(round(m_par[["Percentil 5%"]]), big.mark = ","),
          format(round(m_par[["Percentil 95%"]]), big.mark = ",")),
  sprintf("La mediana paramétrica (%s) queda por debajo del determinista: la volatilidad 'resta' rendimiento compuesto.",
          format(round(m_par[["Mediana (50%)"]]), big.mark = ",")),
  sprintf("Probabilidad de terminar el año con pérdida: %.2f%% (paramétrica) vs 0%% (determinista).",
          m_par[["Probabilidad de perder dinero"]] * 100))

# 7.8 Gráficos Monte Carlo
fmt_dolar <- scales::label_dollar(big.mark = ",", accuracy = 1)

# (a) Histograma de la paramétrica con determinista y percentiles (estilo ModelRisk)
g_hist <- ggplot(data.frame(v = val_par[, meses_simulacion]), aes(x = v)) +
  geom_histogram(bins = 50, fill = "#f4a6a6", colour = "#d62728", linewidth = 0.2) +
  geom_vline(xintercept = m_par[["Percentil 5%"]],  linetype = "dashed") +
  geom_vline(xintercept = m_par[["Percentil 95%"]], linetype = "dashed") +
  geom_vline(xintercept = m_det[["Valor final promedio"]], colour = "#1f77b4", linewidth = 1) +
  annotate("label", x = m_par[["Percentil 5%"]], y = Inf, vjust = 1.3, size = 3,
           label = paste("5% =", fmt_dolar(m_par[["Percentil 5%"]]))) +
  annotate("label", x = m_par[["Percentil 95%"]], y = Inf, vjust = 1.3, size = 3,
           label = paste("95% =", fmt_dolar(m_par[["Percentil 95%"]]))) +
  annotate("label", x = m_det[["Valor final promedio"]], y = Inf, vjust = 3, size = 3,
           colour = "#1f77b4", label = paste("Determinista =", fmt_dolar(m_det[["Valor final promedio"]]))) +
  scale_x_continuous(labels = fmt_dolar) +
  labs(title = "Monte Carlo paramétrico vs determinista: valor final a 12 meses",
       subtitle = sprintf("%s simulaciones | Inversión %s | Normal(%.2f%%, %.2f%%) mensual",
                          format(n_simulaciones, big.mark = ","), fmt_dolar(inversion_inicial),
                          kp_mc * 100, sd_mc * 100),
       x = "Valor final", y = "Frecuencia") +
  theme_minimal(base_size = 12)

# (b) Trayectorias: banda 5%-95% y mediana de cada modelo + línea determinista
g_tray <- ggplot(trayectorias, aes(x = Mes)) +
  geom_ribbon(aes(ymin = P5, ymax = P95, fill = Modelo), alpha = 0.2) +
  geom_line(aes(y = P50, colour = Modelo), linewidth = 0.9) +
  geom_line(data = data.frame(Mes = c(0, seq_len(meses_simulacion)),
                              v = c(inversion_inicial, val_det[1, ])),
            aes(x = Mes, y = v, colour = "Determinista"), linewidth = 1.1, linetype = "dashed") +
  scale_colour_manual(values = c("Determinista" = "#1f77b4", "Paramétrica" = "#d62728",
                                 "Histórica" = "#2ca02c")) +
  scale_fill_manual(values = c("Paramétrica" = "#d62728", "Histórica" = "#2ca02c")) +
  scale_x_continuous(breaks = 0:meses_simulacion) +
  scale_y_continuous(labels = fmt_dolar) +
  labs(title = "Evolución del portafolio: mediana y banda 5%-95% por mes",
       x = "Mes", y = "Valor del portafolio", colour = NULL, fill = "Banda 5%-95%") +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")

# (c) Distribución del rendimiento anual de los tres modelos
g_modelos <- ggplot(rbind(data.frame(Modelo = "Paramétrica", r = sims$`Rend. anual paramétrica`),
                          data.frame(Modelo = "Histórica",   r = sims$`Rend. anual histórica`)),
                    aes(x = r, colour = Modelo, fill = Modelo)) +
  geom_density(alpha = 0.15, linewidth = 0.9) +
  geom_vline(aes(xintercept = m_det[["Rendimiento anual promedio (M)"]], linetype = "Determinista"),
             colour = "#1f77b4", linewidth = 1) +
  scale_colour_manual(values = c("Paramétrica" = "#d62728", "Histórica" = "#2ca02c")) +
  scale_fill_manual(values = c("Paramétrica" = "#d62728", "Histórica" = "#2ca02c")) +
  scale_linetype_manual(values = c("Determinista" = "solid"), name = NULL) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Rendimiento anual: los tres modelos",
       x = "Rendimiento a 12 meses", y = "Densidad", colour = NULL, fill = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")

graficos_mc <- c(hist = "mc_parametrica_vs_determinista.png",
                 tray = "mc_trayectorias.png",
                 mod  = "mc_tres_modelos.png")
ggsave(graficos_mc[["hist"]], g_hist,    width = 10, height = 6, dpi = 150)
ggsave(graficos_mc[["tray"]], g_tray,    width = 10, height = 6, dpi = 150)
ggsave(graficos_mc[["mod"]],  g_modelos, width = 10, height = 6, dpi = 150)
print(g_hist); print(g_tray); print(g_modelos)

# ------------------------------------------------------------------------------
# 8. Consola
# ------------------------------------------------------------------------------
cat("\n=== Estadísticas por empresa ===\n"); print(estadisticas[, 1:8], digits = 4)
cat("\n=== Pesos óptimos ===\n");          print(pesos_mostrar, digits = 4, row.names = FALSE)
cat("\n=== Portafolios ===\n");             print(resumen_portafolios, digits = 4)
# Formato legible: porcentajes con %, montos con $ y separador de miles
formatear <- function(df, filas_pct) {
  for (j in 2:ncol(df)) df[[j]] <- ifelse(seq_len(nrow(df)) %in% filas_pct,
    sprintf("%.2f%%", df[[j]] * 100), paste0("$", trimws(format(round(df[[j]]), big.mark = ","))))
  df
}
cat("\n=== Monte Carlo (", n_simulaciones, "simulaciones,", meses_simulacion, "meses) ===\n")
print(formatear(resumen_mc, es_pct_mc), row.names = FALSE, right = TRUE)
cat("\n=== Paramétrica vs Determinista ===\n")
print(formatear(comp, es_pct_comp), row.names = FALSE, right = TRUE)
cat("\n", paste("-", conclusiones, collapse = "\n "), "\n")

# ------------------------------------------------------------------------------
# 9. Exportar a Excel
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

# Monte Carlo: resumen de los tres modelos
dolar <- createStyle(numFmt = "$#,##0")
addWorksheet(wb, "MC Resumen")
f <- escribir("MC Resumen", resumen_mc, 1, 1,
              sprintf("Monte Carlo: %s simulaciones de %d meses, inversión %s (portafolio de máximo Sharpe)",
                      format(n_simulaciones, big.mark = ","), meses_simulacion,
                      format(inversion_inicial, big.mark = ",")))
estilo("MC Resumen", dolar, 3:(2 + nrow(resumen_mc)), 2:4)
estilo("MC Resumen", pct, 2 + es_pct_mc, 2:4)
f2 <- escribir("MC Resumen", comp, f, 1, "Comparación: Paramétrica vs Determinista")
estilo("MC Resumen", dolar, (f + 2):(f + 1 + nrow(comp)), 2:4)
estilo("MC Resumen", pct, f + 1 + es_pct_comp, 2:4)
writeData(wb, "MC Resumen", "Conclusiones", startRow = f2, startCol = 1)
addStyle(wb, "MC Resumen", titulo, rows = f2, cols = 1)
writeData(wb, "MC Resumen", conclusiones, startRow = f2 + 1, startCol = 1)
setColWidths(wb, "MC Resumen", 1:4, widths = c(48, 18, 20, 20))
insertImage(wb, "MC Resumen", graficos_mc[["hist"]], startRow = 1, startCol = 6,
            width = 9, height = 5.4, units = "in")

# Monte Carlo: determinista mes a mes
addWorksheet(wb, "MC Determinista")
escribir("MC Determinista", tabla_det, 1, 1,
         sprintf("Método determinista: rendimiento fijo de %.4f%% cada mes", kp_mc * 100))
estilo("MC Determinista", pct, 3:(2 + meses_simulacion), 2)
estilo("MC Determinista", dolar, 3:(2 + meses_simulacion), 3:4)
setColWidths(wb, "MC Determinista", 1:4, widths = c(10, 14, 14, 14))

# Monte Carlo: trayectorias y simulaciones
addWorksheet(wb, "MC Trayectorias")
escribir("MC Trayectorias", trayectorias, 1, 1, "Valor del portafolio por mes (percentiles)")
estilo("MC Trayectorias", dolar, 3:(2 + nrow(trayectorias)), 3:6)
setColWidths(wb, "MC Trayectorias", 1:6, widths = c(8, 14, 14, 14, 14, 14))
insertImage(wb, "MC Trayectorias", graficos_mc[["tray"]], startRow = 1, startCol = 8,
            width = 9, height = 5.4, units = "in")
insertImage(wb, "MC Trayectorias", graficos_mc[["mod"]], startRow = 30, startCol = 8,
            width = 9, height = 5.4, units = "in")

addWorksheet(wb, "MC Simulaciones")
writeData(wb, "MC Simulaciones", sims, headerStyle = encab)
estilo("MC Simulaciones", dolar, 2:(n_simulaciones + 1), c(2, 4))
estilo("MC Simulaciones", pct,   2:(n_simulaciones + 1), c(3, 5))
setColWidths(wb, "MC Simulaciones", 1:5, widths = c(12, 22, 22, 22, 22))
freezePane(wb, "MC Simulaciones", firstRow = TRUE)

addWorksheet(wb, "MC Histórico")
writeData(wb, "MC Histórico",
          data.frame(Fecha = index(rend), "Rendimiento mensual del portafolio" = rp_hist,
                     check.names = FALSE), headerStyle = encab)
estilo("MC Histórico", pct, 2:(length(rp_hist) + 1), 2)
setColWidths(wb, "MC Histórico", 1:2, widths = c(12, 34))

saveWorkbook(wb, archivo_salida, overwrite = TRUE)
cat("\nArchivos generados:", archivo_salida, ",", archivo_grafico, "y",
    paste(graficos_mc, collapse = ", "), "\n")
