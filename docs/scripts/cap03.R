# Capítulo 3 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
carreras <- c("TEO", "EDUC", "ADMN", "ENFE", "PSIC", "ING")
pob <- subset(reg, Ano >= 2015 & EstadoNota %in% c("Aprobado", "Reprobado") & Nota > 0 & Codigo_carrera %in% carreras)
notas <- pob$Nota
N <- length(notas); mu <- mean(notas); sigma <- sqrt(mean((notas - mu)^2))

set.seed(2026)
replicate(3, mean(sample(notas, 25)))

set.seed(2026)
medias   <- replicate(5000, mean(sample(notas, 25)))
medianas <- replicate(5000, median(sample(notas, 25)))
par(mfrow = c(1, 2)); par_libro()
hist(medias, breaks = 40, col = COL["azul"], border = "white", main = "Media", xlab = "", ylab = "", xlim = c(78, 96))
abline(v = mean(notas), col = COL["oro"], lwd = 2)
hist(medianas, breaks = 40, col = COL["verde"], border = "white", main = "Mediana", xlab = "", ylab = "", xlim = c(78, 96))
abline(v = median(notas), col = COL["oro"], lwd = 2)
round(c(ee_media = sd(medias), ee_mediana = sd(medianas)), 3)

set.seed(2026)
m1 <- replicate(5000, mean(sample(notas, 25))); m2 <- replicate(5000, median(sample(notas, 25)))

set.seed(2026)
ns <- c(4, 16, 64)
sims <- lapply(ns, function(n) replicate(5000, mean(sample(notas, n))))
ee_sim <- sapply(sims, sd); ee_teo <- sigma / sqrt(ns)

set.seed(2026)
par(mfrow = c(1, 3)); par_libro()
for (n in c(4, 16, 64)) {
  m <- replicate(5000, mean(sample(notas, n)))
  hist(m, breaks = 40, col = COL["azul"], border = "white", main = paste("n =", n),
       xlab = "Media muestral", ylab = "", xlim = c(65, 100))
  abline(v = mean(notas), col = COL["oro"], lwd = 2)
}

set.seed(2026)
par_libro()
plot(NA, xlim = c(1, 2000), ylim = c(2, 5), log = "x", xlab = "Número de lanzamientos (escala logarítmica)",
     ylab = "Media acumulada")
cols <- c(COL["azul"], COL["rojo"], COL["verde"], COL["oro"])
for (j in 1:4) lines(cumsum(sample(1:6, 2000, TRUE)) / (1:2000), col = cols[j], lwd = 1.5)
abline(h = 3.5, lty = 2, lwd = 2)

set.seed(2026)
par(mfrow = c(2, 3), mar = c(3.8, 3.5, 2, 0.8), cex.axis = 0.85, las = 1)
for (pobl in list(rivers, notas)) {
  hist(pobl, breaks = 30, col = COL["gris"], border = "white", main = "Población", xlab = "", ylab = "")
  s_p <- sqrt(mean((pobl - mean(pobl))^2))
  for (n in c(5, 30)) {
    m <- replicate(5000, mean(sample(pobl, n, replace = TRUE)))
    hist(m, breaks = 40, freq = FALSE, col = COL["azul"], border = "white", main = paste("Medias, n =", n), xlab = "", ylab = "")
    curve(dnorm(x, mean(pobl), s_p / sqrt(n)), add = TRUE, col = COL["oro"], lwd = 2)
  }
}

suma_dados <- function(k) { p <- rep(1/6, 6); d <- p
  if (k > 1) for (i in 2:k) d <- convolve(d, rev(p), type = "open")
  setNames(d, k:(6 * k)) }
par(mfrow = c(1, 4)); par_libro()
for (k in c(1, 2, 3, 5)) barplot(suma_dados(k), col = COL["azul"], border = NA, main = paste(k, if (k == 1) "dado" else "dados"), ylab = "", cex.names = 0.7)

set.seed(2026)
par(mfrow = c(1, 2)); par_libro()
for (n in c(5, 30)) {
  m <- replicate(2000, mean(sample(rivers, n, replace = TRUE)))
  qqnorm(m, main = paste("n =", n), pch = 16, cex = 0.4, col = COL["azul"], xlab = "Cuantiles teóricos", ylab = "Cuantiles de las medias")
  qqline(m, col = COL["rojo"], lwd = 2)
}

mu_t <- 400 * 2.5; sd_t <- 4 * sqrt(400); p_1100 <- 1 - pnorm(1100, mu_t, sd_t); q999 <- qnorm(0.999, mu_t, sd_t)

set.seed(2026)
sapply(c(10, 1000, 100000), function(n) mean(rcauchy(n)))   # no se estabiliza
sapply(c(10, 1000, 100000), function(n) mean(rnorm(n)))     # sí se estabiliza

ee32 <- 40 / sqrt(36); z32 <- (215 - 200) / ee32; p32 <- 1 - pnorm(z32)

p70 <- mean(notas < 70)
set.seed(2026)
ph20 <- replicate(5000, mean(sample(notas, 20) < 70))
ph200 <- replicate(5000, mean(sample(notas, 200) < 70))

p <- mean(notas < 70)
set.seed(2026)
par(mfrow = c(1, 2)); par_libro()
for (n in c(20, 200)) {
  ph <- replicate(5000, mean(sample(notas, n) < 70))
  st <- 1 / n
  hist(ph, breaks = seq(-st / 2, 1 + st / 2, by = st), freq = FALSE, xlim = c(0, 0.6),
       col = COL["azul"], border = "white", main = paste("n =", n), xlab = "Proporción muestral", ylab = "")
  curve(dnorm(x, p, sqrt(p * (1 - p) / n)), add = TRUE, col = COL["oro"], lwd = 2)
}

ee33 <- sqrt(0.155 * 0.845 / 150); p33 <- 1 - pnorm((0.20 - 0.155) / ee33)
p33b <- 1 - pbinom(29, 150, 0.155)

n <- 150; p <- 0.155; m <- n * p; s <- sqrt(n * p * (1 - p))
c(exacta = 1 - pbinom(29, n, p),
  normal_sin_corr = 1 - pnorm(30, m, s),
  normal_con_corr = 1 - pnorm(29.5, m, s))

Nr <- length(rivers); sr <- sqrt(mean((rivers - mean(rivers))^2))
set.seed(2026)
fpc_res <- t(sapply(c(10, 50, 100), function(n) {
  sim <- sd(replicate(5000, mean(sample(rivers, n))))
  c(n = n, frac = n / Nr, sin = sr / sqrt(n), con = sr / sqrt(n) * sqrt((Nr - n) / (Nr - 1)), sim = sim)
}))

set.seed(2026)
n <- 8; B <- 10000
chi <- replicate(B, { x <- rnorm(n, 50, 10); (n - 1) * var(x) / 100 })
tt  <- replicate(B, { x <- rnorm(n, 50, 10); (mean(x) - 50) / (sd(x) / sqrt(n)) })
ff  <- replicate(B, var(rnorm(8, 50, 10)) / var(rnorm(12, 50, 10)))
par(mfrow = c(1, 3)); par_libro()
hist(chi, breaks = 50, freq = FALSE, col = COL["azul"], border = "white", main = "(n−1)S²/σ²", xlab = "", ylab = "")
curve(dchisq(x, 7), add = TRUE, col = COL["oro"], lwd = 2)
hist(tt[abs(tt) < 6], breaks = 50, freq = FALSE, col = COL["azul"], border = "white", main = "(X̄−μ)/(S/√n)", xlab = "", ylab = "")
curve(dt(x, 7), add = TRUE, col = COL["oro"], lwd = 2)
hist(ff[ff < 6], breaks = 50, freq = FALSE, col = COL["azul"], border = "white", main = "S₁²/S₂²", xlab = "", ylab = "")
curve(df(x, 7, 11), add = TRUE, col = COL["oro"], lwd = 2)
