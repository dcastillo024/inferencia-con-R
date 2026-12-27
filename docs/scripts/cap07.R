# Capítulo 7 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)

region <- function(colas, titulo) {
  curve(dnorm(x), -4, 4, lwd = 2, xlab = "z", ylab = "", main = titulo, cex.main = 0.95)
  pinta <- function(a, b) { xs <- seq(a, b, length.out = 100); polygon(c(a, xs, b), c(0, dnorm(xs), 0), col = adjustcolor(COL["rojo"], 0.5), border = NA) }
  if (colas == 2) { pinta(-4, -1.96); pinta(1.96, 4) } else pinta(1.645, 4)
}
par(mfrow = c(1, 2)); par_libro()
region(2, "Bilateral, α = 0,05"); region(1, "Unilateral derecha, α = 0,05")

z71 <- (156.2 - 150) / (24 / sqrt(49)); p71 <- 1 - pnorm(z71)

is_cur <- grepl("^IS", reg$Curso) & !is.na(reg$Nota) & reg$Nota > 0
rep_hist <- with(reg[is_cur & reg$Ano < 2024, ], mean(Nota < 70))
rec <- reg[is_cur & reg$Ano >= 2024, ]
x_rec <- sum(rec$Nota < 70); n_rec <- nrow(rec)
ph <- x_rec / n_rec
p0 <- round(rep_hist, 2)
z_rec <- (ph - p0) / sqrt(p0 * (1 - p0) / n_rec)
p_rec <- 2 * pnorm(-abs(z_rec))
bt_rec <- binom.test(x_rec, n_rec, p0)

is_cur <- grepl("^IS", reg$Curso) & !is.na(reg$Nota) & reg$Nota > 0
rec <- reg[is_cur & reg$Ano >= 2024, ]
binom.test(sum(rec$Nota < 70), nrow(rec), p = 0.12)

p72 <- 1 - pbinom(7, 10, 0.5); p72b <- binom.test(8, 10)$p.value

binom.test(8, 10, p = 0.5)$p.value      # bilateral
binom.test(80, 100, p = 0.5)$p.value    # la misma proporción con 100 lanzamientos

set.seed(2026)
p_h0 <- replicate(10000, t.test(rnorm(20))$p.value)
p_h1 <- replicate(10000, t.test(rnorm(20, 0.5))$p.value)
par(mfrow = c(1, 2)); par_libro()
hist(p_h0, breaks = 20, col = COL["gris"], border = "white", main = "Sin efecto", xlab = "Valor p", ylab = "")
abline(v = 0.05, col = COL["rojo"], lwd = 2)
hist(p_h1, breaks = 20, col = COL["azul"], border = "white", main = "Efecto moderado", xlab = "Valor p", ylab = "")
abline(v = 0.05, col = COL["rojo"], lwd = 2)
c(sin_efecto = mean(p_h0 < 0.05), con_efecto = mean(p_h1 < 0.05))

set.seed(2026)
ph0 <- replicate(10000, t.test(rnorm(20))$p.value); ph1 <- replicate(10000, t.test(rnorm(20, 0.5))$p.value)

n <- round(10^seq(1, 4, length.out = 60))
pz <- 2 * pnorm(-0.1 * sqrt(n))
par_libro()
plot(n, pz, log = "xy", type = "l", lwd = 2, col = COL["azul"], xlab = "Tamaño de muestra (escala log)", ylab = "Valor p (escala log)")
abline(h = 0.05, lty = 2, col = COL["rojo"])

dibuja <- function(alfa) {
  zc <- qnorm(1 - alfa); d <- 2.5
  curve(dnorm(x), -3.5, 6, lwd = 2, col = COL["gris"], ylab = "", xlab = "Estadístico", main = paste("α =", alfa), cex.main = 0.95)
  curve(dnorm(x, d), add = TRUE, lwd = 2, col = COL["azul"])
  xs <- seq(zc, 6, length.out = 100); polygon(c(zc, xs, 6), c(0, dnorm(xs), 0), col = adjustcolor(COL["rojo"], 0.6), border = NA)
  xs <- seq(-3.5, zc, length.out = 100); polygon(c(-3.5, xs, zc), c(0, dnorm(xs, d), 0), col = adjustcolor(COL["oro"], 0.5), border = NA)
  abline(v = zc, lty = 2)
  round(c(beta = pnorm(zc, d), potencia = 1 - pnorm(zc, d)), 3)
}
par(mfrow = c(1, 2)); par_libro()
dibuja(0.05); dibuja(0.01)

set.seed(2026)
rech <- replicate(5000, { x <- rnorm(49, 156, 24); (mean(x) - 150) / (24 / 7) > qnorm(0.95) })
beta_sim <- 1 - mean(rech); beta_teo <- pnorm(qnorm(0.95) - 6 / (24 / 7))

d <- seq(0, 1.2, by = 0.02)
pot <- function(n) sapply(d, function(dd) power.t.test(n = n, delta = dd, sd = 1, type = "one.sample")$power)
par_libro()
plot(d, pot(10), type = "l", lwd = 2, col = COL["rojo"], ylim = c(0, 1), xlab = "Tamaño del efecto (desviaciones estándar)", ylab = "Potencia")
lines(d, pot(30), lwd = 2, col = COL["oro"]); lines(d, pot(100), lwd = 2, col = COL["azul"])
abline(h = c(0.05, 0.8), lty = c(3, 2))
legend("bottomright", c("n = 10", "n = 30", "n = 100"), col = c(COL["rojo"], COL["oro"], COL["azul"]), lwd = 2, bty = "n")

pw74 <- power.t.test(n = 49, delta = 6, sd = 24, type = "one.sample", alternative = "one.sided")$power
n74 <- ceiling(power.t.test(delta = 6, sd = 24, power = 0.9, type = "one.sample", alternative = "one.sided")$n)

npp <- ceiling(power.prop.test(p1 = 0.14, p2 = 0.10, power = 0.8)$n)
npp2 <- ceiling(power.prop.test(p1 = 0.14, p2 = 0.12, power = 0.8)$n)

power.prop.test(p1 = 0.14, p2 = 0.10, power = 0.8)$n
power.prop.test(p1 = 0.14, p2 = 0.12, power = 0.8)$n   # efecto la mitad de grande

x <- sleep$extra[sleep$group == 2] - sleep$extra[sleep$group == 1]   # diferencias pareadas
t.test(x, mu = 0)$p.value       # prueba de H0: diferencia media = 0
t.test(x)$conf.int              # intervalo del 95 %: no contiene el 0
t.test(x, mu = 1)$p.value       # H0: diferencia = 1 hora: no se rechaza

xs <- sleep$extra[sleep$group == 2] - sleep$extra[sleep$group == 1]
ic75 <- t.test(xs)$conf.int

m <- 1:50
par_libro()
plot(m, 1 - 0.95^m, type = "b", pch = 16, cex = 0.6, col = COL["rojo"], ylim = c(0, 1),
     xlab = "Número de pruebas", ylab = "P(al menos un falso positivo)")
abline(h = 0.05, lty = 2)

set.seed(2026)
p <- replicate(20, t.test(rnorm(25), rnorm(25))$p.value)   # 20 pruebas SIN ningún efecto real
c(sin_corregir = sum(p < 0.05),
  bonferroni   = sum(p.adjust(p, "bonferroni") < 0.05),
  holm         = sum(p.adjust(p, "holm") < 0.05),
  BH           = sum(p.adjust(p, "BH") < 0.05))

pv8 <- c(0.001, 0.008, 0.013, 0.021, 0.035, 0.12, 0.31, 0.64)
m8 <- length(pv8); umbral <- 0.05 * (1:m8) / m8
kbh <- max(which(sort(pv8) <= umbral))

set.seed(2026)
espia <- function() { x <- rnorm(10)
  repeat { if (t.test(x)$p.value < 0.05) return(TRUE); if (length(x) >= 100) return(FALSE); x <- c(x, rnorm(5)) } }
tasa_espia <- mean(replicate(3000, espia()))
