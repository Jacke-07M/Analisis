# Pronósticos de la tasa de desempleo mensual, 2019-01 a 2021-12
# Ejecutar desde la carpeta del proyecto: Rscript scripts/02_pronosticos_mensuales.R
d <- read.csv("data/desempleo_descompuesto.csv")
d$fecha <- as.Date(d$fecha)
d$t <- seq_len(nrow(d))
d$mes <- factor(as.integer(format(d$fecha, "%m")), levels = 1:12)
# Periodo de choque elegido al observar la serie (tasas >= 12 %)
d$covid <- as.numeric(d$fecha >= as.Date("2020-05-01") & d$fecha <= as.Date("2021-05-01"))

serie <- function(x) ts(x$tasa_desempleo, start = c(2019, 1), frequency = 12)
modelos <- list(
  Naive = function(tr, nu) rep(tail(tr$tasa_desempleo, 1), nrow(nu)),
  Naive_estacional = function(tr, nu)
    rep(tail(tr$tasa_desempleo, 12), length.out = nrow(nu)),
  Holt_Winters = function(tr, nu) as.numeric(predict(
    HoltWinters(serie(tr), seasonal = "additive"), n.ahead = nrow(nu))),
  Tendencia_estacional = function(tr, nu)
    predict(lm(tasa_desempleo ~ t + mes, tr), nu),
  Tendencia_estacional_covid = function(tr, nu)
    predict(lm(tasa_desempleo ~ t + mes + covid, tr), nu)
)

# Prueba: entrenar hasta junio 2021 y pronosticar julio-diciembre 2021
tr <- d[d$fecha <= as.Date("2021-06-01"), ]
te <- d[d$fecha >  as.Date("2021-06-01"), ]
prueba <- t(sapply(modelos, function(f) {
  e <- te$tasa_desempleo - f(tr, te)
  c(MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
    MAPE = 100 * mean(abs(e / te$tasa_desempleo)))
}))

# Pronóstico 2022 con los 36 meses
fut <- data.frame(fecha = seq(as.Date("2022-01-01"), by = "month", length.out = 12),
                  t = 37:48, mes = factor(1:12, levels = 1:12), covid = 0)
pron <- data.frame(fecha = fut$fecha, sapply(modelos, function(f) f(d, fut)))

cat("\nPrueba jul-dic 2021\n"); print(round(prueba, 2))
cat("\nPronóstico 2022\n"); print(format(pron, digits = 3), row.names = FALSE)
print(summary(lm(tasa_desempleo ~ t + mes + covid, d)))
write.csv(round(prueba, 2), "resultados/mensual_prueba.csv")
write.csv(pron, "resultados/mensual_pronostico_2022.csv", row.names = FALSE)

png("resultados/pronosticos_mensuales.png", 1600, 900, res = 160)
cols <- c("grey40", "#E69F00", "#0072B2", "#009E73", "#D55E00")
plot(d$fecha, d$tasa_desempleo, type = "o", pch = 16,
     xlim = range(c(d$fecha, fut$fecha)),
     ylim = range(c(d$tasa_desempleo, pron[, -1])),
     xlab = "Fecha", ylab = "Tasa de desempleo (%)",
     main = "Tasa de desempleo: observado y pronóstico 2022")
for (i in 1:5) lines(fut$fecha, pron[[i + 1]], col = cols[i], lwd = 2)
legend("topleft", names(pron)[-1], col = cols, lwd = 2, bty = "n")
invisible(dev.off())
