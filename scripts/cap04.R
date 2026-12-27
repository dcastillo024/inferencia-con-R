# Capítulo 4 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
is <- subset(reg, grepl("^IS", Curso))
notas241 <- subset(reg, Curso == "IS241" & EstadoNota %in% c("Aprobado", "Reprobado"))

x <- c(12.1, 11.8, 12.4, 12.0, 11.9, 12.3, 25.0, 12.2)   # un tiempo anómalo: 25,0
c(media = mean(x), mediana = median(x), recortada = mean(x, trim = 0.125),
  medio_rango = (min(x) + max(x)) / 2)

set.seed(2026)
blanco <- function(sesgo, de, titulo) {
  plot(NA, xlim = c(-3, 3), ylim = c(-3, 3), asp = 1, axes = FALSE, xlab = "", ylab = "", main = titulo, cex.main = 0.9)
  for (r in c(2.8, 2, 1.2, 0.4)) symbols(0, 0, circles = r, inches = FALSE, add = TRUE, fg = COL["gris"])
  points(rnorm(25, sesgo, de), rnorm(25, sesgo, de), pch = 16, col = COL["azul"])
  points(0, 0, pch = 3, col = COL["rojo"], cex = 2, lwd = 2)
}
par(mfrow = c(2, 2), mar = c(0.5, 0.5, 2, 0.5))
blanco(0, 0.3, "Sin sesgo, poca varianza"); blanco(0, 1.1, "Sin sesgo, mucha varianza")
blanco(1.4, 0.3, "Con sesgo, poca varianza");  blanco(1.4, 1.1, "Con sesgo, mucha varianza")

set.seed(2026)
pob_n <- rnorm(1e5); B <- 5000; n <- 15
simu <- replicate(B, { x <- rnorm(n); c(media = mean(x), mediana = median(x)) })
res41 <- apply(simu, 1, function(v) c(sesgo = mean(v), varianza = var(v), ecm = mean(v^2)))

set.seed(2026)
ns <- c(5, 10, 20, 50, 100, 200, 500, 1000)
q <- sapply(ns, function(n) quantile(replicate(1000, mean(sample(discoveries, n, TRUE))), c(0.025, 0.5, 0.975)))
par_libro()
plot(ns, q[2, ], log = "x", type = "b", pch = 16, col = COL["azul"], ylim = range(q),
     xlab = "Tamaño de muestra n (escala logarítmica)", ylab = "Estimación de λ")
polygon(c(ns, rev(ns)), c(q[1, ], rev(q[3, ])), col = adjustcolor(COL["azul"], 0.2), border = NA)
abline(h = mean(discoveries), col = COL["oro"], lwd = 2)

set.seed(2026)
contam <- c(0, 0.05, 0.1, 0.15, 0.2)
ecm <- sapply(contam, function(e) {
  r <- replicate(3000, { k <- rbinom(1, 20, e); x <- c(rnorm(20 - k), rnorm(k, 0, 10))
                          c(media = mean(x), mediana = median(x), recortada = mean(x, trim = 0.1)) })
  rowMeans(r^2) })
par_libro()
matplot(100 * contam, t(ecm), type = "b", pch = 16, lty = 1, lwd = 2, col = c(COL["rojo"], COL["verde"], COL["azul"]),
        xlab = "Observaciones contaminadas (%)", ylab = "ECM")
legend("topleft", c("Media", "Mediana", "Media recortada 10 %"), col = c(COL["rojo"], COL["verde"], COL["azul"]), lwd = 2, bty = "n")

set.seed(2026)
nn <- c(3, 5, 10, 30)
v <- sapply(nn, function(n) { s <- replicate(20000, { x <- rnorm(n, 0, 10); c(n1 = var(x), n0 = var(x) * (n - 1) / n) }); rowMeans(s) })

set.seed(2026)
nn <- c(3, 5, 10, 30)
v <- sapply(nn, function(n) { s <- replicate(20000, { x <- rnorm(n, 0, 10); c(var(x), var(x) * (n - 1) / n) }); rowMeans(s) })
par_libro()
barplot(v, beside = TRUE, names.arg = paste("n =", nn), col = c(COL["azul"], COL["rojo"]), border = NA,
        ylim = c(0, 110), ylab = "Promedio de las estimaciones")
abline(h = 100, lwd = 2, lty = 2)
legend("bottomright", c("Divide entre n − 1", "Divide entre n"), fill = c(COL["azul"], COL["rojo"]), bty = "n")

oz <- na.omit(airquality$Ozone)
a_mm <- mean(oz)^2 / var(oz); b_mm <- mean(oz) / var(oz)

oz <- na.omit(airquality$Ozone)
alfa <- mean(oz)^2 / var(oz); beta <- mean(oz) / var(oz)
c(alfa = alfa, beta = beta)
1 - pgamma(100, shape = alfa, rate = beta)    # P(ozono > 100) según el modelo
mean(oz > 100)                                # proporción observada

x44 <- sum(notas241$EstadoNota == "Aprobado"); n44 <- nrow(notas241)

x <- sum(notas241$EstadoNota == "Aprobado"); n <- nrow(notas241)
loglik <- function(p) x * log(p) + (n - x) * log(1 - p)
par_libro()
curve(loglik(x), 0.6, 0.97, lwd = 2.5, col = COL["azul"], xlab = "p", ylab = "Log-verosimilitud")
abline(v = x / n, lty = 2, col = COL["rojo"], lwd = 2)

oz <- na.omit(airquality$Ozone)
nll_gamma <- function(par) {                     # par = c(log alfa, log beta)
  -sum(dgamma(oz, shape = exp(par[1]), rate = exp(par[2]), log = TRUE))
}
inicio <- log(c(mean(oz)^2 / var(oz), mean(oz) / var(oz)))   # empezar en los momentos
ajuste <- optim(inicio, nll_gamma)
emv <- exp(ajuste$par)
rbind(momentos = exp(inicio), max_verosimilitud = emv)

nll <- function(par) -sum(dgamma(oz, shape = exp(par[1]), rate = exp(par[2]), log = TRUE))
emv45 <- exp(optim(log(c(a_mm, b_mm)), nll)$par)

par_libro()
hist(oz, breaks = 20, freq = FALSE, col = COL["gris"], border = "white", main = "",
     xlab = "Ozono (partes por mil millones)", ylab = "Densidad", ylim = c(0, 0.022))
curve(dgamma(x, exp(inicio[1]), exp(inicio[2])), add = TRUE, col = COL["rojo"], lwd = 2.5)
curve(dgamma(x, emv[1], emv[2]), add = TRUE, col = COL["azul"], lwd = 2.5)
legend("topright", c("Momentos", "Máx. verosimilitud"), col = c(COL["rojo"], COL["azul"]), lwd = 2.5, bty = "n")

lam <- mean(discoveries); ee_lam <- sqrt(lam / length(discoveries))

p_hat <- mean(notas241$EstadoNota == "Aprobado")
rel <- function(p, n) n * (p_hat * log(p / p_hat) + (1 - p_hat) * log((1 - p) / (1 - p_hat)))
par_libro()
curve(rel(x, 142), 0.55, 0.98, lwd = 2.5, col = COL["azul"], ylim = c(-8, 0), xlab = "p", ylab = "Log-verosimilitud relativa")
curve(rel(x, 20), add = TRUE, lwd = 2.5, col = COL["oro"])
abline(h = -1.92, lty = 2)
legend("bottomleft", c("n = 142", "n = 20"), col = c(COL["azul"], COL["oro"]), lwd = 2.5, bty = "n")

nll_p <- function(p) -(x * log(p) + (n - x) * log(1 - p))
aj <- optim(0.5, nll_p, method = "Brent", lower = 0.01, upper = 0.99, hessian = TRUE)
ee <- sqrt(1 / aj$hessian)
c(emv = aj$par, error_estandar = ee, formula = sqrt(aj$par * (1 - aj$par) / n))

cur <- subset(is, EstadoNota %in% c("Aprobado", "Reprobado", "Retirado"))
m_todos <- mean(cur$Nota); m_aprob <- mean(cur$Nota[cur$EstadoNota == "Aprobado"])
m_term <- mean(cur$Nota[cur$EstadoNota != "Retirado"])
p_ret <- mean(cur$EstadoNota == "Retirado")

carreras <- c("TEO", "EDUC", "ADMN", "ENFE", "PSIC", "ING")
pob <- subset(reg, Ano >= 2015 & EstadoNota %in% c("Aprobado", "Reprobado") & Nota > 0 & Codigo_carrera %in% carreras)
pred <- mean(pob$Nota)
sg <- aggregate(Nota ~ Codigo_carrera, data = pob, FUN = function(v) c(n = length(v), sesgo = pred - mean(v), recm = sqrt(mean((pred - v)^2))))
sg <- data.frame(Carrera = sg$Codigo_carrera, sg$Nota)
sg <- sg[match(carreras, sg$Carrera), ]
