# ==============================================================================
# Precios de cierre y rendimientos MENSUALES de una lista de empresas
#
# Lee las empresas de un Excel (columnas: Empresa | Ticker | ...), descarga los
# precios de Yahoo Finance con quantmod y exporta un Excel con:
#   - Precios      : cierre mensual de cada empresa
#   - Rendimientos : cambio porcentual mensual (como el "Change %" de investing.com)
#   - Empresas     : la lista original + estado de la descarga
#
# Paquetes: install.packages(c("quantmod", "readxl", "openxlsx"))
# ==============================================================================

library(quantmod)
library(readxl)
library(openxlsx)

# ------------------------------------------------------------------------------
# 0. PARÁMETROS  <- lo único que se edita
# ------------------------------------------------------------------------------
archivo_empresas <- "empresas_30.xlsx"
archivo_salida   <- "precios_rendimientos_mensuales.xlsx"

primer_mes <- "2021-12"   # primer mes con rendimiento
ultimo_mes <- "2026-11"   # último mes COMPLETO (no incluir el mes en curso)

# ------------------------------------------------------------------------------
# 1. Leer la lista de empresas
# ------------------------------------------------------------------------------
empresas <- as.data.frame(read_excel(archivo_empresas))
names(empresas)[1:2] <- c("Empresa", "Ticker")
empresas$Empresa <- trimws(empresas$Empresa)
empresas$Ticker  <- toupper(trimws(empresas$Ticker))
empresas <- empresas[!is.na(empresas$Ticker) & empresas$Ticker != "", ]
empresas <- empresas[!duplicated(empresas$Ticker), ]
cat("Empresas en el archivo:", nrow(empresas), "\n\n")

# ------------------------------------------------------------------------------
# 2. Descargar precios y pasarlos a mensuales
# ------------------------------------------------------------------------------
# Se descarga desde un mes antes de primer_mes: el rendimiento del primer mes
# necesita el cierre del mes anterior.
desde <- seq(as.Date(paste0(primer_mes, "-01")), by = "-1 month", length.out = 2)[2]
hasta <- seq(as.Date(paste0(ultimo_mes, "-01")), by = "1 month",  length.out = 2)[2]

cierre_mensual <- function(ticker) {
  diario  <- getSymbols(ticker, src = "yahoo", from = desde, to = hasta,
                        auto.assign = FALSE)
  # Diario -> mensual; la fecha queda como el primer día del mes (igual que investing.com)
  mensual <- to.monthly(diario, indexAt = "firstof", name = ticker)
  # Cierre sin ajustar por dividendos (sí ajustado por splits)
  cierre  <- Cl(mensual)
  colnames(cierre) <- ticker
  cierre
}

precios_lista <- list()
empresas$Estado <- NA_character_

for (i in seq_len(nrow(empresas))) {
  tk <- empresas$Ticker[i]
  cat(sprintf("[%2d/%d] %-12s ", i, nrow(empresas), tk))
  p <- tryCatch(cierre_mensual(tk), error = function(e) {
    empresas$Estado[i] <<- paste("Error:", conditionMessage(e)); NULL })
  if (!is.null(p)) {
    precios_lista[[tk]] <- p
    empresas$Estado[i] <- "OK"
    cat("OK\n")
  } else cat("FALLÓ\n")
  Sys.sleep(0.3)   # pausa corta para no saturar a Yahoo
}

if (length(precios_lista) == 0) stop("No se pudo descargar ninguna empresa.")

# ------------------------------------------------------------------------------
# 3. Armar tablas de precios y rendimientos
# ------------------------------------------------------------------------------
precios_xts <- do.call(merge, precios_lista)
# merge() "limpia" los nombres (2222.SR -> X2222.SR, BRK-B -> BRK.B); restauramos los tickers
colnames(precios_xts) <- names(precios_lista)

# Rendimiento simple mensual: (P_t / P_t-1) - 1
rend_xts <- ROC(precios_xts, type = "discrete", na.pad = TRUE)
colnames(rend_xts) <- colnames(precios_xts)

# Recortar al periodo pedido. Los precios incluyen el mes anterior (base del cálculo).
precios_xts <- precios_xts[paste0(format(desde, "%Y-%m"), "/", ultimo_mes)]
rend_xts    <- rend_xts[paste0(primer_mes, "/", ultimo_mes)]

# Nombres de columnas: el nombre de la empresa en lugar del ticker
tickers_ok <- colnames(precios_xts)
nombres_ok <- empresas$Empresa[match(tickers_ok, empresas$Ticker)]

a_tabla <- function(x) {
  df <- data.frame(Fecha = index(x), coredata(x), check.names = FALSE)
  names(df) <- c("Fecha", nombres_ok)
  df[order(df$Fecha, decreasing = TRUE), ]   # más reciente primero, como investing.com
}
precios      <- a_tabla(precios_xts)
rendimientos <- a_tabla(rend_xts)

# Empresas con meses sin datos (p. ej. empezaron a cotizar después de primer_mes)
meses_con_dato <- colSums(!is.na(rend_xts))
empresas$`Meses con rendimiento` <- unname(meses_con_dato[empresas$Ticker])
empresas$`Meses con rendimiento`[is.na(empresas$`Meses con rendimiento`)] <- 0
empresas$Estado[empresas$Estado == "OK" &
                empresas$`Meses con rendimiento` < nrow(rend_xts)] <- "OK (historia incompleta)"

cat("\nMeses de rendimiento:", nrow(rendimientos),
    "(", format(min(rendimientos$Fecha), "%m/%Y"), "a",
    format(max(rendimientos$Fecha), "%m/%Y"), ")\n")
cat("Descargadas:", length(tickers_ok), "de", nrow(empresas), "empresas\n")
if (any(empresas$Estado != "OK")) {
  cat("\nRevisar:\n")
  print(empresas[empresas$Estado != "OK", c("Empresa", "Ticker", "Estado")], row.names = FALSE)
}

# ------------------------------------------------------------------------------
# 4. Exportar a Excel
# ------------------------------------------------------------------------------
wb    <- createWorkbook()
encab <- createStyle(textDecoration = "bold", border = "bottom", wrapText = TRUE,
                     halign = "center", valign = "center")
pct   <- createStyle(numFmt = "0.00%")
num   <- createStyle(numFmt = "#,##0.00")
fecha <- createStyle(numFmt = "mm/yyyy")
n_col <- length(nombres_ok) + 1

agregar_hoja <- function(nombre, df, estilo_valores) {
  addWorksheet(wb, nombre)
  writeData(wb, nombre, df, headerStyle = encab)
  addStyle(wb, nombre, fecha, rows = 2:(nrow(df) + 1), cols = 1)
  addStyle(wb, nombre, estilo_valores, rows = 2:(nrow(df) + 1), cols = 2:n_col,
           gridExpand = TRUE)
  setColWidths(wb, nombre, 1:n_col, widths = c(10, rep(14, n_col - 1)))
  setRowHeights(wb, nombre, 1, 32)
  freezePane(wb, nombre, firstRow = TRUE, firstCol = TRUE)
}

agregar_hoja("Precios", precios, num)
agregar_hoja("Rendimientos", rendimientos, pct)

addWorksheet(wb, "Empresas")
writeData(wb, "Empresas", empresas, headerStyle = encab)
setColWidths(wb, "Empresas", 1:ncol(empresas), widths = "auto")
freezePane(wb, "Empresas", firstRow = TRUE)

saveWorkbook(wb, archivo_salida, overwrite = TRUE)
cat("\nArchivo generado:", archivo_salida, "\n")
cat("Nota: los precios están en la moneda local de cada bolsa.\n")