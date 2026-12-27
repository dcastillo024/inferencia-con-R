# Capítulo 8 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
is241 <- reg[reg$Curso == "IS241" & !is.na(reg$Nota) & reg$Nota > 0, ]
isrec <- reg[grepl("^IS", reg$Curso) & !is.na(reg$Nota) & reg$Nota > 0 & reg$Ano >= 2024, ]

z81 <- (497.6 - 500) / (6 / sqrt(30)); p81 <- 2 * pnorm(-abs(z81))
ic81 <- 497.6 + c(-1, 1) * 1.96 * 6 / sqrt(30)

nz <- c(5, 10, 30, 100); stat <- 2.1
zt <- data.frame(n = nz, p_z = 2 * pnorm(-stat), p_t = 2 * pt(-stat, nz - 1))

tt82 <- t.test(is241$Nota, mu = 75)

is241 <- reg[reg$Curso == "IS241" & !is.na(reg$Nota) & reg$Nota > 0, ]
t.test(is241$Nota, mu = 75)

comp <- c(41.2, 38.7, 44.9, 40.1, 39.5, 43.8, 42.6, 40.9)
tt_c <- t.test(comp, mu = 45, alternative = "less")

comp <- c(41.2, 38.7, 44.9, 40.1, 39.5, 43.8, 42.6, 40.9)
t.test(comp, mu = 45, alternative = "less")

par(mfrow = c(1, 2)); par_libro()
hist(is241$Nota, breaks = 12, col = COL["azul"], border = "white", main = "Histograma", xlab = "Nota", ylab = "Frecuencia")
qqnorm(is241$Nota, pch = 16, cex = 0.6, col = COL["azul"], main = "Cuantiles normales", xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
qqline(is241$Nota, col = COL["rojo"], lwd = 2)

set.seed(2026)
rob <- sapply(c(10, 30, 100), function(n) c(
  normal = mean(replicate(4000, t.test(rnorm(n), mu = 0)$p.value < 0.05)),
  exponencial = mean(replicate(4000, t.test(rexp(n), mu = 1)$p.value < 0.05))))

par_libro()
curve(dnorm(x), -4.5, 4.5, lwd = 3, col = COL["azul"], xlab = "Valor", ylab = "Densidad")
for (k in c(2, 5, 20)) curve(dt(x, k), add = TRUE, lwd = 1.5, lty = match(k, c(2, 5, 20)) + 1, col = COL["oro"])
legend("topright", c("Normal", "t, 2 gl", "t, 5 gl", "t, 20 gl"), lwd = c(3, 1.5, 1.5, 1.5), lty = c(1, 2, 3, 4),
       col = c(COL["azul"], rep(COL["oro"], 3)), bty = "n")

gl <- c(4, 9, 19, 29, 59, 119, Inf)
crit <- data.frame(gl = gl, t_0.975 = round(qt(0.975, gl), 3), t_0.95 = round(qt(0.95, gl), 3))
crit

z83 <- (14 / 600 - 0.01) / sqrt(0.01 * 0.99 / 600); pz83 <- 1 - pnorm(z83)
b83 <- binom.test(14, 600, p = 0.01, alternative = "greater")
pb83 <- 1 - pbinom(13, 600, 0.01)

binom.test(14, 600, p = 0.01, alternative = "greater")

k <- 0:20; pk <- dbinom(k, 600, 0.01)
par_libro()
barplot(pk, names.arg = k, col = ifelse(k >= 14, COL["rojo"], COL["gris"]), border = NA,
        xlab = "Número de discos que fallan", ylab = "Probabilidad bajo H₀")

r241 <- reg[reg$Curso == "IS241" & !is.na(reg$Nota), ]
x0 <- sum(r241$Nota == 0); n0 <- nrow(r241)
pc1 <- prop.test(x0, n0, p = 0.08)$p.value; pc0 <- prop.test(x0, n0, p = 0.08, correct = FALSE)$p.value
pb0 <- binom.test(x0, n0, p = 0.08)$p.value

x90 <- sum(isrec$Nota >= 90); n90 <- nrow(isrec)
pt90 <- prop.test(x90, n90, p = 0.4); bt90 <- binom.test(x90, n90, p = 0.4)

pot_bin <- function(n, p0 = 0.01, p1 = 0.02, a = 0.05) {
  c <- qbinom(1 - a, n, p0) + 1          # menor c con P(X >= c | p0) <= a
  1 - pbinom(c - 1, n, p1)
}
nn <- seq(100, 2000, by = 10); pw <- sapply(nn, pot_bin)
par_libro()
plot(nn, pw, type = "l", lwd = 2, col = COL["azul"], ylim = c(0, 1), xlab = "Número de discos", ylab = "Potencia")
abline(h = 0.8, lty = 2); abline(v = 600, lty = 3, col = COL["gris"])

pot_bin <- function(n, p0 = 0.01, p1 = 0.02, a = 0.05) { c <- qbinom(1 - a, n, p0) + 1; 1 - pbinom(c - 1, n, p1) }
nn <- seq(100, 3000, by = 10); pw <- sapply(nn, pot_bin); n80 <- nn[which(pw >= 0.8)[1]]

n84 <- 25; s84 <- 8.1; sig0 <- 6
x84 <- (n84 - 1) * s84^2 / sig0^2; p84 <- 1 - pchisq(x84, n84 - 1)
ic84 <- sqrt((n84 - 1) * s84^2 / qchisq(c(0.975, 0.025), n84 - 1))

n <- 25; s <- 8.1; sigma0 <- 6
chi2 <- (n - 1) * s^2 / sigma0^2
c(estadistico = chi2, valor_p = 1 - pchisq(chi2, df = n - 1))

set.seed(2026)
chi_t <- function(gen, s2, n = 40) mean(replicate(4000, { x <- gen(n); st <- (n - 1) * var(x) / s2; st > qchisq(0.975, n - 1) | st < qchisq(0.025, n - 1) }))
cr_norm <- chi_t(rnorm, 1); cr_t5 <- chi_t(function(n) rt(n, 5), 5 / 3)

s241 <- sd(is241$Nota); n241 <- nrow(is241)
x241 <- (n241 - 1) * s241^2 / 12^2; p241 <- 1 - pchisq(x241, n241 - 1)
set.seed(2026); bs <- replicate(4000, sd(sample(is241$Nota, replace = TRUE)))

d <- seq(-0.8, 0.8, by = 0.01); se <- 1 / 5
bil <- pnorm(-1.96 - d / se) + 1 - pnorm(1.96 - d / se)
uni <- 1 - pnorm(1.645 - d / se)
par_libro()
plot(d, bil, type = "l", lwd = 2, col = COL["azul"], ylim = c(0, 1), xlab = "Efecto real (μ − μ₀)", ylab = "Potencia")
lines(d, uni, lwd = 2, col = COL["oro"]); abline(h = 0.05, lty = 3)
legend("top", c("Bilateral", "Unilateral derecha"), col = c(COL["azul"], COL["oro"]), lwd = 2, bty = "n")

tt85 <- t.test(isrec$Nota, mu = 80, alternative = "greater")

informe_media <- function(x, mu0, alternativa = "two.sided", etiqueta = "la media", unidad = "") {
  x <- x[!is.na(x)]
  tt <- t.test(x, mu = mu0, alternative = alternativa)
  rel <- c(two.sided = "es distinta de", greater = "es mayor que", less = "es menor que")[alternativa]
  ev <- if (tt$p.value < 0.05) "Hay evidencia de que" else "No hay evidencia suficiente de que"
  li <- if (is.finite(tt$conf.int[1])) f(tt$conf.int[1], 1) else "-∞"
  ls <- if (is.finite(tt$conf.int[2])) f(tt$conf.int[2], 1) else "∞"
  paste0(ev, " ", etiqueta, " ", rel, " ", f(mu0, 1), unidad, ". ",
         "Estimación: ", f(mean(x), 1), unidad, " (n = ", length(x), "); ",
         "IC 95 %: [", li, "; ", ls, "]; t = ", f(tt$statistic, 2), ", gl = ", tt$parameter,
         ", valor p = ", ifelse(tt$p.value < 0.0001, "< 0,0001", f(tt$p.value, 4)), ".")
}
informe_media(is241$Nota, 75, etiqueta = "la nota media de IS241")
informe_media(isrec$Nota, 80, "greater", etiqueta = "la nota media de los cursos IS desde 2024")
informe_media(comp, 45, "less", etiqueta = "el tiempo medio de compilación", unidad = " s")
