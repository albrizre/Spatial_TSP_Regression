# Evaluar predicciones a cuatro semanas, sin usar datos de evaluación al ajustar.
# Solo requiere openxlsx; los cálculos restantes usan R base.
library(openxlsx)
semanas <- read.xlsx("Data/ventas_seminario.xlsx", sheet = "Semanas", detectDates = TRUE)
semanas <- semanas[order(semanas$Week), ]
y <- semanas$Total
h <- 4L
n <- length(y)
stopifnot(n > 2*h, !anyNA(y))
entrenamiento <- y[seq_len(n-h)]
real <- tail(y, h)

# 1. Dos referencias sencillas, horizonte fijo de cuatro semanas
p_ingenua <- rep(tail(entrenamiento, 1), h)
p_media4 <- rep(mean(tail(entrenamiento, 4)), h)

# 2. Suavizado exponencial simple (sin tendencia ni estacionalidad)
alpha <- 0.2
s <- numeric(length(entrenamiento))
s[1] <- entrenamiento[1]
for (i in 2:length(entrenamiento)) {
  s[i] <- alpha * entrenamiento[i] + (1-alpha) * s[i-1]
}
p_ses <- rep(tail(s, 1), h)

# 3. Regresión lineal sobre el índice semanal
t <- seq_along(entrenamiento)
ajuste <- lm(entrenamiento ~ t)
p_lineal <- as.numeric(predict(ajuste, newdata = data.frame(t = (n-h+1):n)))

# 4. Evaluación: MAE menor implica mejor predicción en este periodo
pred <- data.frame(Week = tail(semanas$Week, h), Real = real,
                   Ingenua = p_ingenua, Media4 = p_media4, SES = p_ses, Lineal = p_lineal)
mae <- function(x) mean(abs(real-x))
comparacion <- data.frame(Metodo = c("Ingenua", "Media4", "SES", "Lineal"),
                          MAE = c(mae(p_ingenua), mae(p_media4), mae(p_ses), mae(p_lineal)))
print(pred)
print(comparacion)
plot(y, type = "l", xlab = "Semana", ylab = "Ventas (£)")
abline(v = n-h+0.5, lty = 2)
colores <- c("gray40", "darkgreen", "blue", "red")
for (i in 1:4) {
  lines((n-h+1):n, pred[[i+2]], col = colores[i], lwd = 2)
}
legend("topleft", legend = comparacion$Metodo, col = colores, lty = 1, bty = "n")

dir.create("Resultados", showWarnings = FALSE)
write.xlsx(list(Predicciones = pred, Errores = comparacion),
           "Resultados/prevision_R.xlsx", overwrite = TRUE)
