# Capítulo 13 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))
# Curso simulado: asistencia y nota final de 40 estudiantes (datos hipotéticos)
set.seed(13)
asis <- round(pmin(100, pmax(40, rnorm(40, 82, 12))))
nota <- round(pmin(100, pmax(20, 18 + 0.72 * asis + rnorm(40, 0, 8))))
curso <- data.frame(asistencia = asis, nota = nota)
# Notas medias por curso en dos períodos (registro)
d <- reg[!is.na(reg$Nota) & reg$Nota > 0 & reg$Ano >= 2010 & reg$Ano <= 2025, ]
d$per <- ifelse(d$Ano < 2020, "antes", "despues")
ag <- aggregate(Nota ~ Curso + per, data = d, FUN = function(x) c(m = mean(x), n = length(x)))
ag <- do.call(data.frame, ag)
cw <- reshape(ag, idvar = "Curso", timevar = "per", direction = "wide")
cw <- cw[complete.cases(cw) & cw$Nota.n.antes >= 15 & cw$Nota.n.despues >= 15, ]
names(cw) <- c("Curso", "media_antes", "n_antes", "media_despues", "n_despues")

par_libro()
plot(curso$asistencia, curso$nota, pch = 16, col = adjustcolor(COL["azul"], 0.7), xlab = "Asistencia (%)", ylab = "Nota final")

ct <- cor.test(curso$asistencia, curso$nota)

m1 <- lm(nota ~ asistencia, data = curso); b <- coef(m1); sm1 <- summary(m1)

modelo <- lm(nota ~ asistencia, data = curso)
coef(modelo)

par_libro()
plot(curso$asistencia, curso$nota, pch = 16, col = adjustcolor(COL["azul"], 0.7), xlab = "Asistencia (%)", ylab = "Nota final")
segments(curso$asistencia, curso$nota, curso$asistencia, fitted(m1), col = COL["gris"])
abline(m1, col = COL["rojo"], lwd = 2)
points(mean(curso$asistencia), mean(curso$nota), pch = 3, cex = 2, lwd = 3, col = COL["oro"])

m_reg <- lm(media_despues ~ media_antes, data = cw); br <- coef(m_reg); sr <- summary(m_reg)
cr <- cor(cw$media_antes, cw$media_despues)

par_libro()
plot(cw$media_antes, cw$media_despues, pch = 16, col = adjustcolor(COL["azul"], 0.7), xlab = "Nota media 2010-2019", ylab = "Nota media 2020-2025",
     xlim = range(cw[, c(2, 4)]), ylim = range(cw[, c(2, 4)]))
abline(0, 1, lty = 2, col = COL["gris"]); abline(m_reg, col = COL["rojo"], lwd = 2)

summary(modelo)
confint(modelo)

cf <- coef(sm1); ci1 <- confint(m1)

set.seed(7)
par_libro()
plot(NA, xlim = c(45, 100), ylim = c(40, 100), xlab = "Asistencia (%)", ylab = "Nota final")
pend <- replicate(30, { a <- pmin(100, pmax(40, rnorm(40, 82, 12))); y <- 18 + 0.72 * a + rnorm(40, 0, 8)
  m <- lm(y ~ a); abline(m, col = adjustcolor(COL["azul"], 0.35)); coef(m)[2] })
abline(18, 0.72, lwd = 3, col = COL["rojo"])

set.seed(7)
pend <- replicate(2000, { a <- pmin(100, pmax(40, rnorm(40, 82, 12))); y <- 18 + 0.72 * a + rnorm(40, 0, 8); coef(lm(y ~ a))[2] })

r2_res <- summary(lm(nota ~ asistencia, data = subset(curso, asistencia >= 80)))$r.squared

nuevo <- data.frame(asistencia = 90)
predict(modelo, nuevo, interval = "confidence")    # media de los estudiantes con 90 %
predict(modelo, nuevo, interval = "prediction")    # un estudiante con 90 %

pc90 <- predict(m1, data.frame(asistencia = 90), interval = "confidence")
pp90 <- predict(m1, data.frame(asistencia = 90), interval = "prediction")

xs <- data.frame(asistencia = seq(min(curso$asistencia), max(curso$asistencia), length.out = 100))
bc <- predict(m1, xs, interval = "confidence"); bp <- predict(m1, xs, interval = "prediction")
par_libro()
plot(curso$asistencia, curso$nota, pch = 16, col = adjustcolor(COL["gris"], 0.8), xlab = "Asistencia (%)", ylab = "Nota final", ylim = range(bp))
polygon(c(xs$asistencia, rev(xs$asistencia)), c(bp[, 2], rev(bp[, 3])), col = adjustcolor(COL["oro"], 0.25), border = NA)
polygon(c(xs$asistencia, rev(xs$asistencia)), c(bc[, 2], rev(bc[, 3])), col = adjustcolor(COL["azul"], 0.35), border = NA)
lines(xs$asistencia, bc[, 1], col = COL["rojo"], lwd = 2)

par(mfrow = c(1, 2)); par_libro()
plot(fitted(m1), resid(m1), pch = 16, col = adjustcolor(COL["azul"], 0.7), xlab = "Valores ajustados", ylab = "Residuos"); abline(h = 0, lty = 2)
qqnorm(resid(m1), pch = 16, col = adjustcolor(COL["azul"], 0.7), main = "", xlab = "Cuantiles teóricos", ylab = "Residuos"); qqline(resid(m1), col = COL["rojo"], lwd = 2)

par(mfrow = c(2, 2), mar = c(3.8, 3.8, 1.5, 1)); par(cex.axis = 0.8, las = 1)
for (k in 1:4) {
  x <- anscombe[[paste0("x", k)]]; y <- anscombe[[paste0("y", k)]]
  plot(x, y, pch = 16, col = COL["azul"], xlim = c(3, 20), ylim = c(3, 13), main = paste("Conjunto", k), cex.main = 0.9, xlab = "x", ylab = "y")
  abline(lm(y ~ x), col = COL["rojo"], lwd = 2)
}

m3 <- lm(y3 ~ x3, data = anscombe); m4 <- lm(y4 ~ x4, data = anscombe)
round(cooks.distance(m3), 2)          # conjunto 3: un punto con distancia de Cook enorme
round(hatvalues(m4), 2)               # conjunto 4: un punto con apalancamiento máximo (1)

m3 <- lm(y3 ~ x3, data = anscombe); m3s <- lm(y3 ~ x3, data = anscombe[-which.max(cooks.distance(m3)), ])

set.seed(31)
tam <- round(10^seq(2, 5, length.out = 30))
tiempo <- round(0.004 * tam * log2(tam) * exp(rnorm(30, 0, 0.15)), 1)
ml <- lm(tiempo ~ tam); mll <- lm(log(tiempo) ~ log(tam))

par(mfrow = c(1, 2)); par_libro()
plot(fitted(ml), resid(ml), pch = 16, col = COL["azul"], xlab = "Ajustados (lineal)", ylab = "Residuos"); abline(h = 0, lty = 2)
plot(log10(tam), log10(tiempo), pch = 16, col = COL["azul"], xlab = "log10(tamaño)", ylab = "log10(tiempo)"); abline(lm(log10(tiempo) ~ log10(tam)), col = COL["rojo"], lwd = 2)

set.seed(2026)
idx <- sample(nrow(cw), round(0.7 * nrow(cw)))
ent <- cw[idx, ]; pru <- cw[-idx, ]
mv <- lm(media_despues ~ media_antes, data = ent)
recm_ent <- sqrt(mean(resid(mv)^2)); recm_pru <- sqrt(mean((pru$media_despues - predict(mv, pru))^2))
recm_ing <- sqrt(mean((pru$media_despues - pru$media_antes)^2))
