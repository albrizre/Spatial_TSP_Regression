# Generar un informe periódico de ventas desde R.
# Abrir el proyecto RStudio. El fichero de entrada no se modifica.
library(openxlsx)

# 1. Lectura de datos (cambiar la ruta para incorporar una nueva base compatible)
fichero <- "Data/ventas_seminario.xlsx"
ventas <- read.xlsx(fichero, sheet = "Ventas", detectDates = TRUE)
origen <- read.xlsx(fichero, sheet = "Origen")
stopifnot(all(c("Invoice", "Country", "StockCode", "Description", "Quantity",
                "Price", "InvoiceDate") %in% names(ventas)))
stopifnot(all(ventas$Quantity > 0), all(ventas$Price > 0))
ventas$Total <- ventas$Quantity * ventas$Price
if (is.numeric(ventas$InvoiceDate)) {
  ventas$InvoiceDate <- as.Date(ventas$InvoiceDate, origin = "1899-12-30")
} else {
  ventas$InvoiceDate <- as.Date(ventas$InvoiceDate)
}
stopifnot(!anyNA(ventas$InvoiceDate))
ventas$Week <- ventas$InvoiceDate - (as.integer(format(ventas$InvoiceDate, "%u")) - 1L)

# 2. Indicadores por país (la factura es la unidad del pedido)
pedidos <- aggregate(cbind(Total, Quantity) ~ Country + Invoice, ventas, sum)
indicadores <- aggregate(cbind(Total, Quantity) ~ Country, pedidos, sum)
recuento <- aggregate(Invoice ~ Country, pedidos, length)
names(recuento)[2] <- "Pedidos"
indicadores <- merge(indicadores, recuento, by = "Country")
indicadores$Ticket_medio <- indicadores$Total / indicadores$Pedidos

# 3. Resúmenes por producto y semana
productos <- aggregate(cbind(Total, Quantity) ~ StockCode, ventas, sum)
productos <- productos[order(productos$Total, decreasing = TRUE), ]
semanas <- aggregate(cbind(Total, Quantity) ~ Week, ventas, sum)
calendario <- data.frame(Week = seq(min(semanas$Week), max(semanas$Week), by = "week"))
semanas <- merge(calendario, semanas, by = "Week", all.x = TRUE)
# En este conjunto se conoce la cobertura completa. En otro origen, distinguir
# una semana sin ventas de una semana con registros ausentes.
semanas$Total[is.na(semanas$Total)] <- 0
semanas$Quantity[is.na(semanas$Quantity)] <- 0

# 4. Generación y formato del documento Excel
wb <- createWorkbook()
hojas <- list(Indicadores = indicadores, Productos = productos, Semanas = semanas, Origen = origen)
for (nombre in names(hojas)) {
  tabla <- hojas[[nombre]]
  addWorksheet(wb, nombre)
  writeDataTable(wb, nombre, tabla)
  freezePane(wb, nombre, firstRow = TRUE)
  setColWidths(wb, nombre, 1:ncol(tabla), "auto")
  columnas <- which(names(tabla) %in% c("Total", "Ticket_medio"))
  if (length(columnas)) {
    addStyle(wb, nombre, createStyle(numFmt = "0.00"), rows = 2:(nrow(tabla)+1),
             cols = columnas, gridExpand = TRUE, stack = TRUE)
  }
}
# Opcional: gráfico de evolución semanal en la propia hoja
# El fichero Excel se puede abrir y añadir gráficos dinámicos manualmente.
dir.create("Resultados", showWarnings = FALSE)
saveWorkbook(wb, "Resultados/informe_ventas.xlsx", overwrite = TRUE)
