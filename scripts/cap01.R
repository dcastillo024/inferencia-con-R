# Capítulo 1 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
notas241 <- subset(reg, Curso == "IS241" & EstadoNota %in% c("Aprobado", "Reprobado"))
p_rep <- mean(notas241$EstadoNota == "Reprobado")
n_sec <- 30

tab_gear <- table(mtcars$gear) / nrow(mtcars)
vals <- as.numeric(names(tab_gear)); pr <- as.numeric(tab_gear)
Eg <- sum(vals * pr); Vg <- sum((vals - Eg)^2 * pr)

p <- prop.table(table(mtcars$gear))
x <- as.numeric(names(p))
E <- sum(x * p); V <- sum((x - E)^2 * p)
c(esperanza = E, varianza = V, desviacion = sqrt(V))

par(mfrow = c(1, 2)); par_libro()
curve(dunif(x, 0, 10), -1, 11, n = 1001, lwd = 2, ylab = "f(x)", xlab = "x", ylim = c(0, 0.15))
polygon(c(2, 2, 5, 5), c(0, 0.1, 0.1, 0), col = adjustcolor(COL["azul"], 0.45), border = NA)
curve(punif(x, 0, 10), -1, 11, n = 1001, lwd = 2, ylab = "F(x)", xlab = "x")
segments(c(2, 5), 0, c(2, 5), punif(c(2, 5), 0, 10), lty = 2, col = COL["azul"])
segments(-1, 0.9, 9, 0.9, lty = 3, col = COL["rojo"]); segments(9, 0, 9, 0.9, lty = 3, col = COL["rojo"])

E_rep <- n_sec * p_rep; sd_rep <- sqrt(n_sec * p_rep * (1 - p_rep))
P8 <- 1 - pbinom(7, n_sec, p_rep)
q95 <- qbinom(0.95, n_sec, p_rep)

n <- 30; p <- 0.155
1 - pbinom(7, n, p)       # P(X >= 8)
qbinom(0.95, n, p)        # percentil 95
par_libro()
k <- 0:15
barplot(dbinom(k, n, p), names.arg = k, col = ifelse(k >= 8, COL["rojo"], COL["azul"]),
        border = NA, xlab = "Número de reprobados", ylab = "Probabilidad")

set.seed(2026)
homog <- rbinom(1e5, 30, 0.155)
heter <- rbinom(1e5, 20, 0.05) + rbinom(1e5, 10, 0.36)
c(media_homog = mean(homog), media_heter = mean(heter))
c(P8_homog = mean(homog >= 8), P8_heter = mean(heter >= 8))

par(mfrow = c(1, 3)); par_libro()
for (n in c(10, 30, 100)) {
  k <- 0:max(8, round(n * 0.4)); pr <- dbinom(k, n, 0.155)
  plot(k, pr, type = "h", lwd = 3, col = COL["azul"], xlab = "k", ylab = "P(X = k)", main = paste("n =", n))
  curve(dnorm(x, n * 0.155, sqrt(n * 0.155 * 0.845)), add = TRUE, col = COL["oro"], lwd = 2)
}

Ph <- 1 - dhyper(0, 4, 46, 10)
Pb <- 1 - dbinom(0, 10, 4/50)

1 - dhyper(0, m = 4, n = 46, k = 10)   # m: éxitos, n: fracasos, k: tamaño de la muestra

lam <- mean(discoveries)
obs <- table(factor(pmin(discoveries, 7), levels = 0:7))
esp <- c(dpois(0:6, lam), 1 - ppois(6, lam)) * length(discoveries)

lambda <- mean(discoveries)
c(media = lambda, varianza = var(discoveries))
par_libro()
bp <- barplot(table(factor(discoveries, levels = 0:12)), col = COL["azul"], border = NA,
              xlab = "Descubrimientos por año", ylab = "Número de años", ylim = c(0, 30))
points(bp, dpois(0:12, lambda) * 100, pch = 19, col = COL["oro"], cex = 1.3)

p_pico <- 1 - ppois(39, 30)
q999 <- qpois(0.999, 30)

area <- function(a, b, titulo) {
  curve(dnorm(x), -3.5, 3.5, lwd = 2, ylab = "", xlab = "z", main = titulo, cex.main = 0.9)
  xs <- seq(a, b, length.out = 200)
  polygon(c(a, xs, b), c(0, dnorm(xs), 0), col = adjustcolor(COL["azul"], 0.45), border = NA)
}
par(mfrow = c(1, 3)); par_libro()
area(-3.5, 1,   paste("P(Z ≤ 1) =", round(pnorm(1), 3)))
area(1.5, 3.5,  paste("P(Z > 1,5) =", round(1 - pnorm(1.5), 3)))
area(-1, 2,     paste("P(−1 < Z < 2) =", round(pnorm(2) - pnorm(-1), 3)))

temp <- airquality$Temp; mT <- mean(temp); sT <- sd(temp)
p90n <- 1 - pnorm(90, mT, sT); p90e <- mean(temp > 90)
q10 <- qnorm(0.10, mT, sT)

temp <- airquality$Temp
1 - pnorm(90, mean(temp), sd(temp))    # P(X > 90) según el modelo
mean(temp > 90)                        # proporción observada
par(mfrow = c(1, 2)); par_libro()
hist(temp, freq = FALSE, col = COL["azul"], border = "white", main = "", xlab = "Temperatura (°F)", ylab = "Densidad")
curve(dnorm(x, mean(temp), sd(temp)), add = TRUE, col = COL["oro"], lwd = 2.5)
qqnorm(temp, main = "", pch = 16, cex = 0.6, col = COL["azul"], xlab = "Cuantiles teóricos", ylab = "Cuantiles observados")
qqline(temp, col = COL["rojo"], lwd = 2)

mu_t <- 40 + 25 + 15; sd_t <- sqrt(6^2 + 4^2 + 3^2)
p_90 <- 1 - pnorm(90, mu_t, sd_t)

set.seed(2026)
u <- runif(10000)
x <- qexp(u, rate = 3)          # método de la inversa
c(media_simulada = mean(x), media_teorica = 1 / 3)
par_libro()
hist(x, breaks = 60, freq = FALSE, col = COL["azul"], border = "white", main = "", xlab = "Tiempo entre solicitudes (min)", ylab = "Densidad", xlim = c(0, 2))
curve(dexp(x, 3), add = TRUE, lwd = 2.5, col = COL["oro"])

lam_s <- 3
p_esp <- exp(-lam_s * 1); q_90 <- qexp(0.90, lam_s) * 60

set.seed(2026)
sim <- rbinom(100000, size = 30, prob = 0.155)   # 100 000 secciones simuladas
mean(sim >= 8)                                   # frecuencia simulada
1 - pbinom(7, 30, 0.155)                         # probabilidad exacta

set.seed(2026)
colision_sim <- function(k, N = 10000, B = 4000)
  mean(replicate(B, anyDuplicated(sample.int(N, k, replace = TRUE)) > 0))
k <- seq(10, 300, by = 10)
sim <- sapply(k, colision_sim)
exacta <- sapply(k, function(k) 1 - prod((10000 - 0:(k - 1)) / 10000))
par_libro()
plot(k, exacta, type = "l", lwd = 2, col = COL["azul"], xlab = "Número de usuarios", ylab = "P(al menos una colisión)")
points(k, sim, pch = 16, col = COL["oro"])
abline(h = 0.5, lty = 2)
k[which(exacta >= 0.5)[1]]
