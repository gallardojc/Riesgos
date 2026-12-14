# ==============================================================================
# App de análisis de portafolios (Shiny)
#
# Escribes las empresas, marcas qué quieres calcular y presionas "Calcular".
# Datos: Yahoo Finance (quantmod). Resultados en pantalla + descarga en Excel.
#
# Paquetes (una sola vez):
# install.packages(c("shiny", "quantmod", "quadprog", "ggplot2", "openxlsx"))
# Ejecutar: abre este archivo en RStudio y presiona "Run App",
#           o en la consola: shiny::runApp("ruta/a/la/carpeta")
# ==============================================================================

library(shiny)
library(quantmod)
library(quadprog)
library(ggplot2)
library(openxlsx)

# shiny::runApp("/Users/josegallardo/Documents/Personal_development/Maestría UDA/Riesgos /app_riesgos.r", launch.browser = TRUE)

# ==============================================================================
# 1. FUNCIONES DE CÁLCULO (independientes de la interfaz)
# ==============================================================================

var_p <- function(x) mean((x - mean(x))^2)               # VAR.P de Excel
cov_p <- function(R) cov(R) * (nrow(R) - 1) / nrow(R)    # COVARIANCE.P de Excel

# "Walmart = WMT" o solo "WMT", una empresa por línea o separadas por coma
leer_empresas <- function(texto) {
  partes <- trimws(unlist(strsplit(texto, "[\n,;]")))
  partes <- partes[partes != ""]
  if (length(partes) == 0) return(data.frame(Empresa = character(), Ticker = character()))
  tiene_nombre <- grepl("[=:]", partes)
  nombre <- ifelse(tiene_nombre, trimws(sub("[=:].*$", "", partes)), NA)
  ticker <- toupper(trimws(ifelse(tiene_nombre, sub("^.*[=:]", "", partes), partes)))
  nombre <- ifelse(is.na(nombre) | nombre == "", ticker, nombre)
  df <- data.frame(Empresa = nombre, Ticker = ticker, stringsAsFactors = FALSE)
  df[!duplicated(df$Ticker), ]
}

# Rendimientos mensuales (cierre sin ajustar por dividendos, como investing.com)
rend_mensual <- function(ticker, desde, hasta) {
  x <- getSymbols(ticker, src = "yahoo", from = desde, to = hasta, auto.assign = FALSE)
  r <- ROC(Cl(to.monthly(x, indexAt = "firstof", name = ticker)), type = "discrete")
  colnames(r) <- ticker
  r
}

descargar <- function(empresas, primer_mes, ultimo_mes, indice = NULL, progreso = NULL) {
  desde <- seq(as.Date(paste0(primer_mes, "-01")), by = "-1 month", length.out = 2)[2]
  hasta <- seq(as.Date(paste0(ultimo_mes, "-01")), by = "1 month", length.out = 2)[2]
  tickers <- c(empresas$Ticker, indice)
  lista <- list(); avisos <- character()
  for (i in seq_along(tickers)) {
    tk <- tickers[i]
    if (!is.null(progreso)) progreso(i / length(tickers), tk)
    r <- tryCatch(rend_mensual(tk, desde, hasta), error = function(e) {
      avisos <<- c(avisos, paste0("No se pudo descargar ", tk, ": ", conditionMessage(e))); NULL })
    if (!is.null(r)) lista[[tk]] <- r
    Sys.sleep(0.2)
  }
  if (length(lista) == 0) stop("No se pudo descargar ningún ticker.")
  todo <- do.call(merge, lista)
  colnames(todo) <- names(lista)        # merge() cambia nombres como 2222.SR -> X2222.SR
  todo <- todo[paste0(primer_mes, "/", ultimo_mes)]

  mercado <- NULL
  if (!is.null(indice) && indice %in% colnames(todo)) {
    mercado <- todo[, indice]
    todo <- todo[, setdiff(colnames(todo), indice), drop = FALSE]
  }
  incompletas <- colnames(todo)[colSums(is.na(todo)) > 0]
  if (length(incompletas) > 0) {
    avisos <- c(avisos, paste("Excluidas por no tener datos en todos los meses:",
                              paste(incompletas, collapse = ", ")))
    todo <- todo[, setdiff(colnames(todo), incompletas), drop = FALSE]
  }
  if (ncol(todo) < 2) stop("Se necesitan al menos 2 empresas con datos completos.")
  if (!is.null(mercado)) {
    comunes <- index(todo)[!is.na(mercado[index(todo)])]
    todo <- todo[comunes]; mercado <- mercado[comunes]
  }
  R <- coredata(todo)
  nombres <- empresas$Empresa[match(colnames(todo), empresas$Ticker)]
  colnames(R) <- nombres
  list(R = R, fechas = index(todo), tickers = colnames(todo), nombres = nombres,
       mercado = if (!is.null(mercado)) as.numeric(mercado) else NULL,
       avisos = avisos)
}

estadisticas <- function(d, rlr_m) {
  R <- d$R
  data.frame(Empresa = d$nombres, Ticker = d$tickers,
             "Rend. mensual" = colMeans(R), "K anual" = colMeans(R) * 12,
             "Var. mensual" = apply(R, 2, var_p), "Var. anual" = apply(R, 2, var_p) * 12,
             "Desv. mensual" = sqrt(apply(R, 2, var_p)), "Desv. anual" = sqrt(apply(R, 2, var_p) * 12),
             "Coef. variación" = sqrt(apply(R, 2, var_p) * 12) / (colMeans(R) * 12),
             "Máximo" = apply(R, 2, max), "Mínimo" = apply(R, 2, min),
             "Intervalo" = apply(R, 2, max) - apply(R, 2, min),
             "Sharpe" = (colMeans(R) - rlr_m) / sqrt(apply(R, 2, var_p)),
             check.names = FALSE, row.names = NULL)
}

# Optimización (equivale a Solver): pesos >= 0 y suman 100%
optimizar <- function(mu, Sigma, rlr_m) {
  n <- length(mu); S <- Sigma + diag(1e-10, n); cero <- rep(0, n)
  limpiar <- function(w) { w[w < 1e-8] <- 0; w / sum(w) }
  w_min <- limpiar(solve.QP(2 * S, cero, cbind(1, diag(n)), c(1, cero), meq = 1)$solution)
  w_sh <- if (any(mu > rlr_m)) {
    y <- solve.QP(2 * S, cero, cbind(mu - rlr_m, diag(n)), c(1, cero), meq = 1)$solution
    limpiar(y / sum(y))
  } else w_min
  list(sharpe = w_sh, minvar = w_min, iguales = rep(1 / n, n))
}

medidas <- function(w, mu, Sigma, rlr_m) {
  k <- sum(w * mu); s <- sqrt(as.numeric(t(w) %*% Sigma %*% w))
  c(Kp = k, Varianza = s^2, Desviacion = s, Sharpe = (k - rlr_m) / s)
}

frontera <- function(mu, Sigma, w_min, rlr_m, puntos = 40) {
  n <- length(mu); S <- Sigma + diag(1e-10, n); cero <- rep(0, n)
  objetivos <- seq(sum(w_min * mu), max(mu), length.out = puntos)
  W <- t(sapply(objetivos, function(o) {
    s <- tryCatch(solve.QP(2 * S, cero, cbind(1, mu, diag(n)), c(1, o, cero), meq = 2)$solution,
                  error = function(e) rep(NA, n))
    s <- pmax(s, 0); s / sum(s)
  }))
  colnames(W) <- paste("%", names(mu))
  W <- W[complete.cases(W), , drop = FALSE]
  k <- as.numeric(W %*% mu)
  s <- sqrt(rowSums((W %*% Sigma) * W))
  data.frame(N = seq_along(k), "K portafolio" = k, "Desviación" = s,
             "Sharpe" = (k - rlr_m) / s, W, check.names = FALSE)
}

betas_capm <- function(d, rlr_m, w) {
  rm <- d$mercado
  b <- apply(d$R, 2, function(x) cov(x, rm) / var(rm))
  em <- mean(rm)
  df <- data.frame(Empresa = d$nombres, Ticker = d$tickers, Beta = b,
                   "Rend. real mensual" = colMeans(d$R),
                   "Rend. CAPM mensual" = rlr_m + b * (em - rlr_m),
                   check.names = FALSE, row.names = NULL)
  df$`Alfa de Jensen` <- df$`Rend. real mensual` - df$`Rend. CAPM mensual`
  df$Treynor <- (df$`Rend. real mensual` - rlr_m) / b
  list(tabla = df, beta_port = sum(w * b), mercado_m = em, mercado_sd = sqrt(var_p(rm)))
}

# Monte Carlo a N meses sobre un portafolio (rendimiento kp y desviación sd mensuales)
montecarlo <- function(tipo, kp, sd, rp_hist, inversion, meses, n_sim) {
  rend <- switch(tipo,
    determinista = matrix(kp, 1, meses),
    parametrica  = matrix(rnorm(n_sim * meses, kp, sd), n_sim),
    historica    = matrix(sample(rp_hist, n_sim * meses, replace = TRUE), n_sim))
  val <- inversion * t(apply(1 + rend, 1, cumprod))
  if (meses == 1) val <- t(val)
  list(rend = rend, val = val)
}

resumen_mc <- function(sim, inversion, rlr_m, meses) {
  vf <- sim$val[, meses]; ra <- vf / inversion - 1
  sdv <- function(x) if (length(x) > 1) sd(x) else 0
  p <- quantile(vf, c(.01, .05, .5, .95, .99), names = FALSE)
  c("Rendimiento mensual promedio (M)" = mean(sim$rend),
    "Desviación mensual (riesgo)" = sdv(as.numeric(sim$rend)),
    "Rendimiento del periodo promedio (M)" = mean(ra),
    "Desviación del rendimiento del periodo (riesgo)" = sdv(ra),
    "Valor final promedio" = mean(vf), "Desviación del valor final" = sdv(vf),
    "Percentil 1%" = p[1], "Percentil 5%" = p[2], "Mediana" = p[3],
    "Percentil 95%" = p[4], "Percentil 99%" = p[5],
    "VaR 95% (inversión - P5)" = inversion - p[2],
    "CVaR 95%" = inversion - mean(vf[vf <= p[2]]),
    "Probabilidad de pérdida" = mean(vf < inversion),
    "Probabilidad de superar Rlr" = mean(ra > (1 + rlr_m)^meses - 1))
}
FILAS_PCT_MC <- c(1:4, 14:15)

# Formato para mostrar tablas
fmt_tabla <- function(df, pct = character(), dolar = character(), dec = 4) {
  for (cn in names(df)) {
    if (!is.numeric(df[[cn]])) next
    df[[cn]] <- if (all(df[[cn]] == round(df[[cn]]), na.rm = TRUE) && !(cn %in% c(pct, dolar)))
                  as.character(df[[cn]])
                else if (cn %in% pct) sprintf("%.2f%%", df[[cn]] * 100)
                else if (cn %in% dolar) paste0("$", trimws(format(round(df[[cn]]), big.mark = ",")))
                else formatC(df[[cn]], digits = dec, format = "f")
  }
  df
}
fmt_filas <- function(df, filas_pct) {
  for (j in 2:ncol(df)) df[[j]] <- ifelse(seq_len(nrow(df)) %in% filas_pct,
    sprintf("%.2f%%", df[[j]] * 100), paste0("$", trimws(format(round(df[[j]]), big.mark = ","))))
  df
}

# ==============================================================================
# 2. INTERFAZ
# ==============================================================================
ANALISIS <- c(
  "Estadísticas por empresa"            = "est",
  "Matriz de covarianzas y correlación" = "cov",
  "Portafolio óptimo (Solver)"          = "port",
  "Frontera eficiente"                  = "front",
  "Beta y CAPM (riesgo de mercado)"     = "beta",
  "MC Determinista"                     = "mc_det",
  "MC Paramétrica (Normal)"             = "mc_par",
  "MC Histórica (bootstrap)"            = "mc_his",
  "Comparación MC Paramétrica vs Determinista" = "mc_comp")

ui <- fluidPage(
  titlePanel("Análisis de portafolios"),
  sidebarLayout(
    sidebarPanel(width = 3,
      textAreaInput("empresas", "Empresas (una por línea: Nombre = TICKER)", rows = 7,
                    value = "Walmart = WMT\nCoca-Cola = KO\nNVIDIA = NVDA\nTesla = TSLA"),
      helpText("Tickers de Yahoo Finance. Fuera de EE.UU. llevan sufijo: 2330.TW, 7203.T, HSBA.L…"),
      fluidRow(column(6, textInput("primer_mes", "Primer mes", "2021-12")),
               column(6, textInput("ultimo_mes", "Último mes", "2026-11"))),
      numericInput("rlr", "Tasa libre de riesgo anual (%)", 4.17, step = 0.01),
      checkboxGroupInput("analisis", "¿Qué quieres calcular?", choices = ANALISIS,
                         selected = c("est", "port", "front")),
      conditionalPanel("input.analisis && input.analisis.indexOf('beta') > -1",
        textInput("indice", "Índice de mercado para beta", "^GSPC"),
        helpText("^GSPC = S&P 500, ^IXIC = Nasdaq, ^FTSE = Londres, ^N225 = Tokio")),
      conditionalPanel("input.analisis && input.analisis.some(a => a.startsWith('mc'))",
        tags$hr(), strong("Monte Carlo"),
        radioButtons("port_mc", "Portafolio a simular",
                     c("Máximo Sharpe" = "sharpe", "Mínima varianza" = "minvar",
                       "Pesos iguales" = "iguales")),
        numericInput("inversion", "Inversión inicial ($)", 50000, step = 1000),
        fluidRow(column(6, numericInput("meses", "Meses", 12, min = 1)),
                 column(6, numericInput("nsim", "Simulaciones", 10000, min = 100, step = 1000))),
        numericInput("semilla", "Semilla (para repetir resultados)", 123)),
      actionButton("calcular", "Calcular", class = "btn-primary btn-lg", width = "100%"),
      br(), br(),
      downloadButton("excel", "Descargar Excel", style = "width:100%")
    ),
    mainPanel(width = 9,
      uiOutput("avisos"),
      uiOutput("pestanas"))
  )
)

# ==============================================================================
# 3. SERVIDOR
# ==============================================================================
server <- function(input, output, session) {

  # ---- descarga + todos los cálculos al presionar "Calcular"
  res <- eventReactive(input$calcular, {
    emp <- leer_empresas(input$empresas)
    validate(need(nrow(emp) >= 2, "Escribe al menos 2 empresas."))
    sel <- input$analisis
    validate(need(length(sel) > 0, "Marca al menos un análisis."))
    rlr_m <- input$rlr / 100 / 12
    indice <- if ("beta" %in% sel) toupper(trimws(input$indice)) else NULL

    d <- withProgress(message = "Descargando de Yahoo Finance", value = 0, {
      tryCatch(descargar(emp, input$primer_mes, input$ultimo_mes, indice,
                         progreso = function(p, tk) setProgress(p, detail = tk)),
               error = function(e) validate(need(FALSE, conditionMessage(e))))
    })

    out <- list(d = d, sel = sel, rlr_m = rlr_m)
    mu <- colMeans(d$R); Sigma <- cov_p(d$R)
    out$mu <- mu; out$Sigma <- Sigma
    out$est <- estadisticas(d, rlr_m)
    out$pesos <- optimizar(mu, Sigma, rlr_m)
    out$med <- lapply(out$pesos, medidas, mu = mu, Sigma = Sigma, rlr_m = rlr_m)

    if ("front" %in% sel) out$front <- frontera(mu, Sigma, out$pesos$minvar, rlr_m)
    if ("beta" %in% sel) {
      if (is.null(d$mercado)) d$avisos <- c(d$avisos, "No se pudo descargar el índice: no hay beta.")
      else out$beta <- betas_capm(d, rlr_m, out$pesos$sharpe)
      out$d <- d
    }
    if (any(startsWith(sel, "mc"))) {
      w <- out$pesos[[input$port_mc]]
      m <- out$med[[input$port_mc]]
      rp_hist <- as.numeric(d$R %*% w)
      set.seed(input$semilla)
      tipos <- c(mc_det = "determinista", mc_par = "parametrica", mc_his = "historica")
      necesarios <- unique(c(intersect(names(tipos), sel),
                             if ("mc_comp" %in% sel) c("mc_det", "mc_par")))
      out$mc <- lapply(setNames(tipos[necesarios], necesarios), function(t)
        montecarlo(t, m[["Kp"]], m[["Desviacion"]], rp_hist, input$inversion, input$meses, input$nsim))
      out$mc_res <- lapply(out$mc, resumen_mc, inversion = input$inversion,
                           rlr_m = rlr_m, meses = input$meses)
      out$mc_param <- list(kp = m[["Kp"]], sd = m[["Desviacion"]], inversion = input$inversion,
                           meses = input$meses, nsim = input$nsim, port = input$port_mc)
    }
    out
  })

  output$avisos <- renderUI({
    r <- res()
    tagList(
      tags$p(sprintf("%d empresas · %d meses (%s a %s)", ncol(r$d$R), nrow(r$d$R),
                     format(min(r$d$fechas), "%m/%Y"), format(max(r$d$fechas), "%m/%Y"))),
      if (length(r$d$avisos)) div(class = "alert alert-warning",
                                  HTML(paste(r$d$avisos, collapse = "<br>"))))
  })

  # ---- pestañas según lo marcado
  output$pestanas <- renderUI({
    r <- res(); sel <- r$sel
    tabs <- list()
    if ("est" %in% sel) tabs <- c(tabs, list(tabPanel("Estadísticas", br(), tableOutput("t_est"))))
    if ("cov" %in% sel) tabs <- c(tabs, list(tabPanel("Covarianzas",
      h4("Matriz de covarianzas (poblacional, mensual)"), tableOutput("t_cov"),
      h4("Matriz de correlaciones"), tableOutput("t_cor"))))
    if ("port" %in% sel) tabs <- c(tabs, list(tabPanel("Portafolio óptimo",
      h4("Medidas"), tableOutput("t_port"), h4("Pesos"), tableOutput("t_pesos"))))
    if ("front" %in% sel) tabs <- c(tabs, list(tabPanel("Frontera",
      plotOutput("g_front", height = 480), tableOutput("t_front"))))
    if ("beta" %in% sel && !is.null(r$beta)) tabs <- c(tabs, list(tabPanel("Beta y CAPM",
      tableOutput("t_beta_res"), tableOutput("t_beta"), plotOutput("g_sml", height = 420))))
    mc_tabs <- list(mc_det = "MC Determinista", mc_par = "MC Paramétrica", mc_his = "MC Histórica")
    for (k in intersect(names(mc_tabs), sel)) tabs <- c(tabs, list(tabPanel(mc_tabs[[k]],
      tableOutput(paste0("t_", k)), plotOutput(paste0("g_", k), height = 420))))
    if ("mc_comp" %in% sel) tabs <- c(tabs, list(tabPanel("Paramétrica vs Determinista",
      tableOutput("t_comp"), plotOutput("g_comp_hist", height = 420),
      plotOutput("g_comp_tray", height = 420))))
    tabs <- c(tabs, list(tabPanel("Datos", br(), tableOutput("t_datos"))))
    do.call(tabsetPanel, tabs)
  })

  # ---- tablas
  output$t_datos <- renderTable({
    r <- res()
    df <- data.frame(Fecha = format(r$d$fechas, "%m/%Y"), r$d$R, check.names = FALSE)
    fmt_tabla(df[nrow(df):1, ], pct = r$d$nombres)
  }, striped = TRUE)

  output$t_est <- renderTable(fmt_tabla(res()$est,
    pct = c("Rend. mensual", "K anual", "Desv. mensual", "Desv. anual", "Máximo", "Mínimo", "Intervalo"),
    dec = 6), striped = TRUE)

  output$t_cov <- renderTable({
    r <- res(); df <- data.frame(Empresa = r$d$nombres, r$Sigma, check.names = FALSE)
    fmt_tabla(df, dec = 6)
  }, striped = TRUE)
  output$t_cor <- renderTable({
    r <- res(); df <- data.frame(Empresa = r$d$nombres, cor(r$d$R), check.names = FALSE)
    fmt_tabla(df, dec = 2)
  }, striped = TRUE)

  tabla_port <- reactive({
    r <- res(); m <- r$med
    data.frame(Medida = c("Rendimiento mensual (Kp)", "K anual", "Desviación mensual",
                          "Desviación anual", "Índice de Sharpe"),
               "Máximo Sharpe" = c(m$sharpe[["Kp"]], m$sharpe[["Kp"]] * 12, m$sharpe[["Desviacion"]],
                                   m$sharpe[["Desviacion"]] * sqrt(12), m$sharpe[["Sharpe"]]),
               "Mínima varianza" = c(m$minvar[["Kp"]], m$minvar[["Kp"]] * 12, m$minvar[["Desviacion"]],
                                     m$minvar[["Desviacion"]] * sqrt(12), m$minvar[["Sharpe"]]),
               "Pesos iguales" = c(m$iguales[["Kp"]], m$iguales[["Kp"]] * 12, m$iguales[["Desviacion"]],
                                   m$iguales[["Desviacion"]] * sqrt(12), m$iguales[["Sharpe"]]),
               check.names = FALSE)
  })
  output$t_port <- renderTable({
    df <- tabla_port()
    for (j in 2:4) df[[j]] <- ifelse(1:5 <= 4, sprintf("%.2f%%", df[[j]] * 100), sprintf("%.4f", df[[j]]))
    df
  }, striped = TRUE)

  tabla_pesos <- reactive({
    r <- res()
    df <- data.frame(Empresa = r$d$nombres, Ticker = r$d$tickers,
                     "Máximo Sharpe" = r$pesos$sharpe, "Mínima varianza" = r$pesos$minvar,
                     check.names = FALSE)
    df[order(-df$`Máximo Sharpe`, -df$`Mínima varianza`), ]
  })
  output$t_pesos <- renderTable(fmt_tabla(tabla_pesos(), pct = c("Máximo Sharpe", "Mínima varianza")),
                                striped = TRUE)

  # ---- frontera
  output$g_front <- renderPlot({
    r <- res(); f <- r$front; ms <- r$med$sharpe; mv <- r$med$minvar
    x_max <- max(r$est$`Desv. mensual`) * 1.05
    cml <- data.frame(x = c(0, x_max), y = r$rlr_m + ms[["Sharpe"]] * c(0, x_max))
    ggplot() +
      geom_line(data = cml, aes(x, y, colour = "Recta del riesgo"), linewidth = 0.8) +
      geom_path(data = f, aes(`Desviación`, `K portafolio`, colour = "Frontera eficiente"), linewidth = 1.1) +
      geom_point(data = r$est, aes(`Desv. mensual`, `Rend. mensual`, colour = "Empresas"), size = 2.5) +
      geom_text(data = r$est, aes(`Desv. mensual`, `Rend. mensual`, label = Ticker),
                vjust = -0.9, size = 3.3, check_overlap = TRUE) +
      geom_point(aes(ms[["Desviacion"]], ms[["Kp"]], colour = "Máximo Sharpe"), size = 4.5) +
      geom_point(aes(mv[["Desviacion"]], mv[["Kp"]], colour = "Mínima varianza"), size = 4.5) +
      scale_colour_manual(values = c("Frontera eficiente" = "#1f77b4", "Recta del riesgo" = "#7f7f7f",
                                     "Empresas" = "#2ca02c", "Máximo Sharpe" = "#d62728",
                                     "Mínima varianza" = "#ff7f0e")) +
      scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
      coord_cartesian(ylim = c(min(0, min(r$mu)), max(r$mu) * 1.15)) +
      labs(x = "Desviación estándar mensual", y = "Rendimiento mensual", colour = NULL,
           title = sprintf("Frontera eficiente (Sharpe máximo = %.4f)", ms[["Sharpe"]])) +
      theme_minimal(base_size = 14) + theme(legend.position = "bottom")
  })
  output$t_front <- renderTable({
    f <- res()$front
    fmt_tabla(f, pct = setdiff(names(f), c("N", "Sharpe")))
  }, striped = TRUE)

  # ---- beta y CAPM
  output$t_beta_res <- renderTable({
    b <- res()$beta
    data.frame(Medida = c("Índice de mercado", "Rendimiento mensual del mercado",
                          "Desviación mensual del mercado", "Beta del portafolio (máximo Sharpe)"),
               Valor = c(toupper(input$indice), sprintf("%.2f%%", b$mercado_m * 100),
                         sprintf("%.2f%%", b$mercado_sd * 100), sprintf("%.4f", b$beta_port)))
  })
  output$t_beta <- renderTable(fmt_tabla(res()$beta$tabla,
    pct = c("Rend. real mensual", "Rend. CAPM mensual", "Alfa de Jensen")), striped = TRUE)
  output$g_sml <- renderPlot({
    r <- res(); b <- r$beta; t <- b$tabla
    xs <- c(0, max(t$Beta, 1) * 1.15)
    ggplot(t, aes(Beta, `Rend. real mensual`)) +
      geom_line(data = data.frame(x = xs, y = r$rlr_m + xs * (b$mercado_m - r$rlr_m)),
                aes(x, y), colour = "#1f77b4", linewidth = 1) +
      geom_point(colour = "#2ca02c", size = 3) +
      geom_text(aes(label = Ticker), vjust = -0.9, size = 3.3, check_overlap = TRUE) +
      geom_vline(xintercept = 1, linetype = "dotted") +
      scale_y_continuous(labels = scales::percent) +
      labs(title = "Línea del Mercado de Valores (CAPM)",
           subtitle = "Sobre la línea: rinden más de lo que su riesgo de mercado exige (alfa > 0)",
           x = "Beta", y = "Rendimiento mensual") +
      theme_minimal(base_size = 14)
  })

  # ---- Monte Carlo
  tabla_mc <- function(k) {
    v <- res()$mc_res[[k]]
    fmt_filas(data.frame(Medida = names(v), Valor = unname(v)), FILAS_PCT_MC)
  }
  output$t_mc_det <- renderTable(tabla_mc("mc_det"), striped = TRUE)
  output$t_mc_par <- renderTable(tabla_mc("mc_par"), striped = TRUE)
  output$t_mc_his <- renderTable(tabla_mc("mc_his"), striped = TRUE)

  hist_mc <- function(k, titulo, color) {
    r <- res(); s <- r$mc[[k]]; p <- r$mc_param; v <- r$mc_res[[k]]
    vf <- s$val[, p$meses]
    g <- ggplot(data.frame(v = vf), aes(v)) +
      geom_histogram(bins = 50, fill = color, alpha = 0.5, colour = color, linewidth = 0.2) +
      geom_vline(xintercept = c(v[["Percentil 5%"]], v[["Percentil 95%"]]), linetype = "dashed") +
      annotate("label", x = v[["Percentil 5%"]], y = Inf, vjust = 1.3, size = 3.5,
               label = paste("5% =", scales::dollar(v[["Percentil 5%"]], accuracy = 1))) +
      annotate("label", x = v[["Percentil 95%"]], y = Inf, vjust = 1.3, size = 3.5,
               label = paste("95% =", scales::dollar(v[["Percentil 95%"]], accuracy = 1))) +
      scale_x_continuous(labels = scales::dollar) +
      labs(title = titulo, x = sprintf("Valor final a %d meses", p$meses), y = "Frecuencia",
           subtitle = sprintf("%s simulaciones | Inversión %s", format(p$nsim, big.mark = ","),
                              scales::dollar(p$inversion))) +
      theme_minimal(base_size = 14)
    g
  }
  output$g_mc_par <- renderPlot(hist_mc("mc_par", "Monte Carlo paramétrico", "#d62728"))
  output$g_mc_his <- renderPlot(hist_mc("mc_his", "Monte Carlo histórico (bootstrap)", "#2ca02c"))
  output$g_mc_det <- renderPlot({
    r <- res(); p <- r$mc_param; v <- r$mc$mc_det$val[1, ]
    ggplot(data.frame(Mes = 0:p$meses, Valor = c(p$inversion, v)), aes(Mes, Valor)) +
      geom_line(colour = "#1f77b4", linewidth = 1.2) + geom_point(colour = "#1f77b4") +
      scale_y_continuous(labels = scales::dollar) + scale_x_continuous(breaks = 0:p$meses) +
      labs(title = sprintf("Determinista: %.2f%% fijo cada mes", p$kp * 100)) +
      theme_minimal(base_size = 14)
  })

  tabla_comp <- reactive({
    r <- res(); a <- r$mc_res$mc_det; b <- r$mc_res$mc_par
    filas <- c("Valor final promedio", "Rendimiento del periodo promedio (M)",
               "Desviación del rendimiento del periodo (riesgo)", "Desviación mensual (riesgo)",
               "Mediana", "Percentil 5%", "Percentil 95%", "Probabilidad de pérdida")
    df <- data.frame(Medida = filas, Determinista = a[filas], "Paramétrica" = b[filas],
                     check.names = FALSE, row.names = NULL)
    df$Diferencia <- df$`Paramétrica` - df$Determinista
    df
  })
  output$t_comp <- renderTable(fmt_filas(tabla_comp(), c(2, 3, 4, 8)), striped = TRUE)
  output$g_comp_hist <- renderPlot({
    r <- res(); det <- r$mc_res$mc_det[["Valor final promedio"]]
    hist_mc("mc_par", "Paramétrica vs Determinista", "#d62728") +
      geom_vline(xintercept = det, colour = "#1f77b4", linewidth = 1.2) +
      annotate("label", x = det, y = Inf, vjust = 3, colour = "#1f77b4", size = 3.5,
               label = paste("Determinista =", scales::dollar(det, accuracy = 1)))
  })
  output$g_comp_tray <- renderPlot({
    r <- res(); p <- r$mc_param; vp <- r$mc$mc_par$val; vd <- r$mc$mc_det$val[1, ]
    bandas <- data.frame(Mes = 1:p$meses, P5 = apply(vp, 2, quantile, .05),
                         P50 = apply(vp, 2, quantile, .5), P95 = apply(vp, 2, quantile, .95))
    ggplot(bandas, aes(Mes)) +
      geom_ribbon(aes(ymin = P5, ymax = P95), fill = "#d62728", alpha = 0.15) +
      geom_line(aes(y = P50, colour = "Paramétrica (mediana)"), linewidth = 1) +
      geom_line(data = data.frame(Mes = 0:p$meses, v = c(p$inversion, vd)),
                aes(Mes, v, colour = "Determinista"), linewidth = 1.1, linetype = "dashed") +
      scale_colour_manual(values = c("Determinista" = "#1f77b4", "Paramétrica (mediana)" = "#d62728")) +
      scale_y_continuous(labels = scales::dollar) + scale_x_continuous(breaks = 0:p$meses) +
      labs(title = "Trayectorias: banda 5%-95% de la paramétrica vs determinista",
           y = "Valor del portafolio", colour = NULL) +
      theme_minimal(base_size = 14) + theme(legend.position = "bottom")
  })

  # ---- Excel con lo calculado
  output$excel <- downloadHandler(
    filename = function() paste0("analisis_portafolio_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      r <- res(); sel <- r$sel
      wb <- createWorkbook()
      encab <- createStyle(textDecoration = "bold", border = "bottom")
      hoja <- function(nombre, df) {
        addWorksheet(wb, nombre); writeData(wb, nombre, df, headerStyle = encab)
        setColWidths(wb, nombre, seq_len(ncol(df)), widths = "auto")
      }
      hoja("Datos", data.frame(Fecha = r$d$fechas, r$d$R, check.names = FALSE))
      if ("est" %in% sel)  hoja("Estadísticas", r$est)
      if ("cov" %in% sel) {
        hoja("Covarianzas", data.frame(Empresa = r$d$nombres, r$Sigma, check.names = FALSE))
        hoja("Correlaciones", data.frame(Empresa = r$d$nombres, cor(r$d$R), check.names = FALSE))
      }
      if ("port" %in% sel) { hoja("Portafolio", tabla_port()); hoja("Pesos", tabla_pesos()) }
      if ("front" %in% sel) hoja("Frontera", r$front)
      if ("beta" %in% sel && !is.null(r$beta)) hoja("Beta CAPM", r$beta$tabla)
      for (k in intersect(c("mc_det", "mc_par", "mc_his"), sel)) {
        v <- r$mc_res[[k]]
        hoja(c(mc_det = "MC Determinista", mc_par = "MC Paramétrica", mc_his = "MC Histórica")[[k]],
             data.frame(Medida = names(v), Valor = unname(v)))
      }
      if ("mc_comp" %in% sel) hoja("MC Comparación", tabla_comp())
      saveWorkbook(wb, file, overwrite = TRUE)
    })
}

shinyApp(ui, server)