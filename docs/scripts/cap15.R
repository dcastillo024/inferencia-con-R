# Capítulo 15 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))
v_cramer <- function(tab) { x2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic); as.numeric(sqrt(x2 / (sum(tab) * (min(dim(tab)) - 1)))) }

caja <- function(x, y, txt, col = "#EAF0F8", w = 1.6, h = 0.42, cex = 0.66) {
  rect(x - w / 2, y - h / 2, x + w / 2, y + h / 2, col = col, border = COL["azul"]); text(x, y, txt, cex = cex) }
flecha <- function(x0, y0, x1, y1) arrows(x0, y0, x1, y1, length = 0.06, col = COL["gris"])
par(mar = c(0, 0, 0, 0)); plot(NA, xlim = c(0, 10), ylim = c(0, 6), axes = FALSE, xlab = "", ylab = "")
caja(5, 5.6, "¿Qué tipo de variable es la respuesta?", col = "#F2F2F2", w = 4)
caja(2.5, 4.6, "Numérica", col = "#FBF7EE", w = 1.4); caja(7.5, 4.6, "Categórica o binaria", col = "#FBF7EE", w = 2.3)
flecha(4.2, 5.38, 2.8, 4.82); flecha(5.8, 5.38, 7.2, 4.82)
xs <- c(0.85, 2.5, 4.15); lab <- c("Un grupo\nt / Wilcoxon\n(cap. 8, 12)", "Dos grupos\nWelch, pareada,\nMann-Whitney\n(cap. 9, 12)", "Tres o más\nANOVA, Welch,\nKruskal-Wallis\n(cap. 11, 12)")
for (k in 1:3) { flecha(2.5, 4.38, xs[k], 3.75); caja(xs[k], 3.3, lab[k], h = 0.85) }
caja(2.5, 1.55, "Con variables numéricas\nexplicativas: regresión\nsimple o múltiple\n(cap. 13, 14)", h = 0.95, w = 2.5); flecha(2.5, 2.86, 2.5, 2.05)
xs2 <- c(6.2, 7.85, 9.4); lab2 <- c("Una proporción\nbinomial exacta\n(cap. 8)", "Dos o más grupos\nz, χ², Fisher\n(cap. 9, 10)", "Ajuste a un\nmodelo: χ²\n(cap. 10)")
for (k in 1:3) { flecha(7.5, 4.38, xs2[k], 3.75); caja(xs2[k], 3.3, lab2[k], h = 0.85, w = 1.5) }
caja(7.85, 1.55, "Binaria con varias\nexplicativas: regresión\nlogística (cap. 14)", h = 0.95, w = 2.5); flecha(7.85, 2.86, 7.85, 2.05)

q1 <- reg[grepl("^IS", reg$Curso) & reg$Ano >= 2015 & reg$Ano <= 2025 & reg$EstadoNota %in% c("Aprobado", "Reprobado"), ]
q1$primero <- substr(q1$Curso, 3, 3) == "1"
x1 <- tapply(q1$EstadoNota == "Reprobado", q1$primero, sum)[c("TRUE", "FALSE")]
n1 <- tapply(q1$EstadoNota == "Reprobado", q1$primero, length)[c("TRUE", "FALSE")]
pt1 <- prop.test(x1, n1); p1 <- x1 / n1

q2 <- reg[reg$Ano >= 2015 & reg$Ano <= 2025 & reg$EstadoNota %in% c("Aprobado", "Reprobado", "Retirado") & reg$carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"), ]
t2 <- table(q2$carrera, Retiro = q2$EstadoNota == "Retirado"); c2 <- chisq.test(t2); v2 <- v_cramer(t2)
pr2 <- sort(prop.table(t2, 1)[, "TRUE"])

d3 <- reg[!is.na(reg$Nota) & reg$Nota > 0 & reg$Ano >= 2010 & reg$Ano <= 2025, ]
d3$per <- ifelse(d3$Ano < 2020, "antes", "despues")
ag <- do.call(data.frame, aggregate(Nota ~ Curso + per, data = d3, FUN = function(x) c(m = mean(x), n = length(x))))
cw <- reshape(ag, idvar = "Curso", timevar = "per", direction = "wide")
cw <- cw[complete.cases(cw) & cw$Nota.n.antes >= 15 & cw$Nota.n.despues >= 15, ]
names(cw) <- c("Curso", "media_antes", "n_antes", "media_despues", "n_despues")
m3 <- lm(media_despues ~ media_antes, data = cw); s3 <- summary(m3); ci3 <- confint(m3)

n_is122 <- sum(reg$Curso == "IS122" & reg$EstadoNota == "Reprobado" & reg$Ano >= 2015 & reg$Ano <= 2025)

## # Esqueleto mínimo de un análisis reproducible
## datos <- read.csv("datos/Record_Unificado_anonimo.csv", encoding = "UTF-8")
## datos <- subset(datos, Ano >= 2015 & Ano <= 2025 & !is.na(Nota) & Nota > 0)   # decisión documentada
## set.seed(2026)
## resultado <- t.test(Nota ~ Ano >= 2020, data = subset(datos, Curso == "IS241"))
## saveRDS(resultado, "salidas/prueba_is241.rds")
## sessionInfo()

nv <- substr(q1$Curso, 3, 3)
xr <- tapply(q1$EstadoNota == "Reprobado", nv, sum); nr <- tapply(q1$EstadoNota == "Reprobado", nv, length)
wr <- t(mapply(function(x, n) prop.test(x, n, correct = FALSE)$conf.int, xr, nr))

nv <- substr(q1$Curso, 3, 3)
xr <- tapply(q1$EstadoNota == "Reprobado", nv, sum); nr <- tapply(q1$EstadoNota == "Reprobado", nv, length)
w <- t(mapply(function(x, n) prop.test(x, n, correct = FALSE)$conf.int, xr, nr))
par_libro()
plot(1:5, 100 * xr / nr, ylim = c(0, max(100 * w[, 2]) * 1.1), pch = 19, cex = 1.3, col = COL["azul"], xaxt = "n", xlab = "Año de la carrera del curso", ylab = "Reprobación (%)")
axis(1, at = 1:5, labels = paste0(1:5, ".º"))
segments(1:5, 100 * w[, 1], 1:5, 100 * w[, 2], lwd = 2, col = COL["azul"])

pg <- reg[reg$Curso %in% c("IS122", "IS233", "IS244", "IS235") & reg$Ano >= 2015 & reg$Ano <= 2025 & !is.na(reg$Nota) & reg$Nota > 0, ]
pg$Curso <- factor(pg$Curso, levels = c("IS122", "IS233", "IS244", "IS235"), labels = c("Prog. I", "Prog. II", "Prog. III", "Estr. datos"))
mu <- tapply(pg$Nota, pg$Curso, mean); se <- tapply(pg$Nota, pg$Curso, function(x) sd(x) / sqrt(length(x)))
par(mfrow = c(1, 2)); par_libro()
barplot(mu, ylim = c(70, 85), xpd = FALSE, col = COL["gris"], border = NA, ylab = "Nota media", cex.names = 0.7, main = "Engañoso", cex.main = 0.9)
plot(1:4, mu, ylim = c(60, 95), pch = 19, col = COL["azul"], xaxt = "n", xlab = "", ylab = "Nota media", xlim = c(0.5, 4.5), main = "Mejor", cex.main = 0.9)
axis(1, at = 1:4, labels = names(mu), cex.axis = 0.7); segments(1:4, mu - 1.96 * se, 1:4, mu + 1.96 * se, lwd = 2, col = COL["azul"])
