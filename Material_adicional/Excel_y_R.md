# Excel y R: guía breve de openxlsx

Abrir `Excel_R_PGPE.Rproj`. Todos los ejemplos usan rutas relativas al proyecto. Instalar `openxlsx` una sola vez.

```r
# install.packages("openxlsx")
library(openxlsx)
```

## 1. Lectura y escritura

```r
ventas <- read.xlsx("Data/ventas_seminario.xlsx", sheet = "Ventas",
                    colNames = TRUE, detectDates = TRUE)
head(ventas)
ventas$Total <- ventas$Quantity * ventas$Price
write.xlsx(ventas, file = "Resultados/ventas_con_total.xlsx", overwrite = TRUE)
```

El argumento de hoja se llama `sheet`; `colNames` indica si la primera fila contiene nombres de variables. No usar `sheetIndex` ni `header` (argumentos de otros paquetes). No asignar el resultado de escritura al nombre `write.xlsx`, para no ocultar la función.

## 2. Generar un libro con varias hojas

```r
resumen <- aggregate(Total ~ Country, data = ventas, FUN = sum)
wb <- createWorkbook()
addWorksheet(wb, "Ventas")
writeDataTable(wb, "Ventas", ventas)
addWorksheet(wb, "Resumen")
writeDataTable(wb, "Resumen", resumen)
freezePane(wb, "Resumen", firstRow = TRUE)
setColWidths(wb, "Resumen", cols = 1:2, widths = "auto")
moneda <- createStyle(numFmt = "0.00")
addStyle(wb, "Resumen", moneda, rows = 2:(nrow(resumen)+1),
         cols = 2, gridExpand = TRUE, stack = TRUE)
saveWorkbook(wb, "Resultados/resumen_ejemplo.xlsx", overwrite = TRUE)
```

## 3. Formato condicional

```r
conditionalFormatting(wb, "Resumen", cols = 2,
                      rows = 2:(nrow(resumen)+1),
                      type = "colourScale",
                      style = c("#D9E7F0", "#FFFFFF", "#DB795F"))
saveWorkbook(wb, "Resultados/resumen_ejemplo.xlsx", overwrite = TRUE)
```

## 4. Actualizar una plantilla existente

```r
plantilla <- loadWorkbook("Plantillas/informe_ventas_plantilla.xlsx")
writeData(plantilla, sheet = "Indicadores", x = resumen,
          startRow = 4, startCol = 1, colNames = TRUE)
saveWorkbook(plantilla, "Resultados/plantilla_rellenada.xlsx", overwrite = TRUE)
```

Las celdas fuera del área de escritura conservan su contenido. Si se usa otra base que produzca menos filas que la anterior, partir de la plantilla vacía para no conservar datos antiguos. Las tablas dinámicas o gráficos complejos pueden requerir actualización manual en Excel.

Los scripts 01 y 02 desarrollan los casos de diagnóstico de regresión y generación de informes del seminario.
