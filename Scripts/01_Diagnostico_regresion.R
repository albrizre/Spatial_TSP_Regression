# Seminario PGPE: diagnóstico de un modelo de regresión múltiple
# Abrir Excel_R_PGPE.Rproj antes de ejecutar. Ejecutar por bloques.
# install.packages("openxlsx") # Solo la primera vez
library(openxlsx)

# 1. Datos y modelo
stack <- read.xlsx("Data/stackloss.xlsx", sheet = "Stackloss")
modelo <- lm(stack.loss ~ Air.Flow + Water.Temp + Acid.Conc., data = stack)
summary(modelo)

# 2. Observaciones atípicas en X e influencia en el ajuste
X <- stack[, c("Air.Flow", "Water.Temp", "Acid.Conc.")]
n <- nrow(X)
md <- mahalanobis(X, center = colMeans(X), cov = cov(X)) # Distancia al cuadrado
cook <- cooks.distance(modelo)
umbral_md <- qchisq(0.975, df = ncol(X)) # Referencia aproximada
umbral_cook <- 4/n # Regla orientativa
resultado <- data.frame(Obs = seq_len(n), stack,
                        Ajustado = fitted(modelo), Residuo = residuals(modelo),
                        Mahalanobis2 = md, Atipico = ifelse(md > umbral_md, "SI", "NO"),
                        Cook = cook, Influyente = ifelse(cook > umbral_cook, "SI", "NO"))
resultado[resultado$Influyente == "SI", ]

# 3. Exportación a Excel
wb <- createWorkbook()
addWorksheet(wb, "Diagnostico")
writeDataTable(wb, "Diagnostico", resultado)
freezePane(wb, "Diagnostico", firstRow = TRUE)
setColWidths(wb, "Diagnostico", cols = 1:ncol(resultado), widths = "auto")
num <- createStyle(numFmt = "0.00")
addStyle(wb, "Diagnostico", num, rows = 2:(n+1), cols = c(6,7,8,10), gridExpand = TRUE, stack = TRUE)
for (j in c(8,10)) {
  conditionalFormatting(wb, "Diagnostico", cols = j, rows = 2:(n+1),
                        type = "colourScale", style = c("#D9E7F0", "#FFFFFF", "#DB795F"))
}
coeficientes <- data.frame(Termino = rownames(coef(summary(modelo))),
                           coef(summary(modelo)), row.names = NULL, check.names = FALSE)
addWorksheet(wb, "Coeficientes")
writeDataTable(wb, "Coeficientes", coeficientes)
setColWidths(wb, "Coeficientes", 1:ncol(coeficientes), "auto")
dir.create("Resultados", showWarnings = FALSE)
saveWorkbook(wb, "Resultados/diagnostico_generado.xlsx", overwrite = TRUE)

# 4. Sensibilidad: comparar ajustes, no borrar observaciones automáticamente
modelo_sin21 <- update(modelo, data = stack[-21, ])
cbind(Completo = coef(modelo), Sin_21 = coef(modelo_sin21))
