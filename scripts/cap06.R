# Capítulo 6 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
is <- subset(reg, grepl("^IS", Curso) & EstadoNota %in% c("Aprobado", "Reprobado"))
is$Periodo2 <- ifelse(is$Ano >= 2020, "2020 en adelante", "Antes de 2020")

oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]; vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
d61 <- mean(oj) - mean(vc); ee61 <- sqrt(var(oj)/30 + var(vc)/30)
w61 <- t.test(oj, vc)$conf.int; df61 <- t.test(oj, vc)$parameter
p61 <- t.test(oj, vc, var.equal = TRUE)$conf.int

t.test(len ~ supp, data = ToothGrowth)$conf.int                    # Welch (por defecto)
t.test(len ~ supp, data = ToothGrowth, var.equal = TRUE)$conf.int  # varianza combinada
par_libro()
stripchart(len ~ supp, data = ToothGrowth, vertical = TRUE, method = "jitter", pch = 16,
           col = adjustcolor(COL["azul"], 0.6), ylab = "Longitud", xlab = "Forma de administración")
segments(c(0.75, 1.75), tapply(ToothGrowth$len, ToothGrowth$supp, mean), c(1.25, 2.25),
         tapply(ToothGrowth$len, ToothGrowth$supp, mean), lwd = 4, col = COL["oro"])

n231 <- subset(reg, Curso == "IS231" & EstadoNota %in% c("Aprobado", "Reprobado"))$Nota
n241 <- subset(reg, Curso == "IS241" & EstadoNota %in% c("Aprobado", "Reprobado"))$Nota
wis <- t.test(n231, n241)$conf.int

set.seed(4)
a <- rnorm(40, 50, 8); b <- rnorm(40, 54.5, 8)
ia <- t.test(a)$conf.int; ib <- t.test(b)$conf.int; idf <- t.test(b, a)$conf.int
par(mfrow = c(1, 2)); par_libro()
plot(c(1, 2), c(mean(a), mean(b)), xlim = c(0.5, 2.5), ylim = range(ia, ib), pch = 16, xaxt = "n",
     xlab = "", ylab = "Media", col = COL["azul"], cex = 1.3)
axis(1, at = 1:2, labels = c("Grupo A", "Grupo B")); segments(1:2, c(ia[1], ib[1]), 1:2, c(ia[2], ib[2]), lwd = 3, col = COL["azul"])
plot(1, mean(b) - mean(a), xlim = c(0.5, 1.5), ylim = c(min(0, idf[1]) - 0.5, idf[2] + 0.5), pch = 16, xaxt = "n",
     xlab = "", ylab = "Diferencia B − A", col = COL["oro"], cex = 1.3)
axis(1, at = 1, labels = "B − A"); segments(1, idf[1], 1, idf[2], lwd = 3, col = COL["oro"]); abline(h = 0, lty = 2)
rbind(A = ia, B = ib, diferencia = idf)

man <- mtcars$mpg[mtcars$am == 1]; aut <- mtcars$mpg[mtcars$am == 0]
w62 <- t.test(man, aut)$conf.int; p62 <- t.test(man, aut, var.equal = TRUE)$conf.int

g1 <- sleep$extra[sleep$group == 1]; g2 <- sleep$extra[sleep$group == 2]
d <- g2 - g1
par63 <- t.test(g2, g1, paired = TRUE)$conf.int
ind63 <- t.test(g2, g1)$conf.int
rho <- cor(g1, g2)

g1 <- sleep$extra[sleep$group == 1]; g2 <- sleep$extra[sleep$group == 2]
t.test(g2, g1, paired = TRUE)$conf.int
par_libro()
plot(NA, xlim = c(0.7, 2.3), ylim = range(sleep$extra), xaxt = "n", xlab = "", ylab = "Horas de sueño adicional")
axis(1, at = 1:2, labels = c("Medicamento 1", "Medicamento 2"))
segments(1, g1, 2, g2, col = COL["azul"], lwd = 1.5)
points(rep(1, 10), g1, pch = 16, col = COL["azul"]); points(rep(2, 10), g2, pch = 16, col = COL["azul"])

set.seed(2026)
base <- rlnorm(15, meanlog = 3, sdlog = 1)            # tiempo base de 15 programas (muy variable)
comp_A <- base * rnorm(15, 1.00, 0.03)                # compilador A
comp_B <- base * rnorm(15, 0.94, 0.03)                # compilador B: ~6 % más rápido
rbind(independientes = t.test(log(comp_B), log(comp_A))$conf.int,
      pareadas       = t.test(log(comp_B), log(comp_A), paired = TRUE)$conf.int)

set.seed(2026)
habilidad <- rnorm(500, 70, 10)
p1 <- habilidad + rnorm(500, 0, 8); p2 <- habilidad + rnorm(500, 0, 8)
bajos <- p1 < quantile(p1, 0.15)
c(media_P1_bajos = mean(p1[bajos]), media_P2_bajos = mean(p2[bajos]))
par_libro()
plot(p1, p2, pch = 16, cex = 0.5, col = ifelse(bajos, COL["rojo"], adjustcolor(COL["gris"], 0.5)),
     xlab = "Parcial 1", ylab = "Parcial 2"); abline(0, 1, lty = 2)

set.seed(2026); hb <- rnorm(500, 70, 10); q1 <- hb + rnorm(500, 0, 8); q2 <- hb + rnorm(500, 0, 8); bj <- q1 < quantile(q1, 0.15)

tb <- table(is$Periodo2, is$EstadoNota == "Reprobado")
x1 <- tb["Antes de 2020", "TRUE"]; n1 <- sum(tb["Antes de 2020", ])
x2 <- tb["2020 en adelante", "TRUE"]; n2 <- sum(tb["2020 en adelante", ])
pa <- x1/n1; pb <- x2/n2; ee64 <- sqrt(pa*(1-pa)/n1 + pb*(1-pb)/n2)
pt64 <- prop.test(c(x2, x1), c(n2, n1))$conf.int

reprob <- c(sum(is$EstadoNota[is$Ano >= 2020] == "Reprobado"), sum(is$EstadoNota[is$Ano < 2020] == "Reprobado"))
total  <- c(sum(is$Ano >= 2020), sum(is$Ano < 2020))
prop.test(reprob, total)$conf.int        # (desde 2020) − (antes de 2020)

ab <- prop.test(c(18, 9), c(120, 115))$conf.int

p_post <- reprob[1] / total[1]; p_pre <- reprob[2] / total[2]
c(diferencia = p_post - p_pre,
  riesgo_relativo = p_post / p_pre,
  razon_odds = (p_post / (1 - p_post)) / (p_pre / (1 - p_pre)))

man <- mtcars$mpg[mtcars$am == 1]; aut <- mtcars$mpg[mtcars$am == 0]
var.test(man, aut)$conf.int          # intervalo para σ²_manual / σ²_automático
var(man) / var(aut)                  # estimación puntual

vt <- var.test(man, aut)$conf.int

n_proporcion <- function(E, conf = 0.95, p = 0.5, N = Inf, respuesta = 1) {
  z <- qnorm(1 - (1 - conf) / 2)
  n0 <- z^2 * p * (1 - p) / E^2
  n <- if (is.finite(N)) n0 / (1 + (n0 - 1) / N) else n0
  ceiling(n / respuesta)
}
n_proporcion(E = 0.05)                                  # población grande
n_proporcion(E = 0.05, N = 1200)                        # 1200 estudiantes
n_proporcion(E = 0.05, N = 1200, respuesta = 0.6)       # y 60 % de respuesta

n0a <- (qnorm(0.975) * 18 / 4)^2; na <- ceiling(n0a / (1 + (n0a - 1) / 600))

Es <- c(0.10, 0.05, 0.03, 0.02, 0.01)
tn <- t(sapply(Es, function(E) c(E = E, n90 = n_proporcion(E, 0.90), n95 = n_proporcion(E), n99 = n_proporcion(E, 0.99))))

E <- seq(0.01, 0.10, by = 0.001)
par_libro()
plot(100 * E, sapply(E, n_proporcion, conf = 0.99), type = "l", lwd = 2, col = COL["rojo"], log = "y",
     xlab = "Margen de error (puntos porcentuales)", ylab = "Tamaño de muestra (escala log.)")
lines(100 * E, sapply(E, n_proporcion), lwd = 2, col = COL["azul"])
lines(100 * E, sapply(E, n_proporcion, conf = 0.90), lwd = 2, col = COL["oro"])
legend("topright", c("99 %", "95 %", "90 %"), col = c(COL["rojo"], COL["azul"], COL["oro"]), lwd = 2, bty = "n")

n66 <- ceiling(2 * (qnorm(0.975) * 30 / 8)^2)

power.t.test(delta = 15, sd = 30, sig.level = 0.05, power = 0.80)$n    # n por grupo
power.prop.test(p1 = 0.155, p2 = 0.10, power = 0.80)$n                 # dos tasas de reprobación

n <- 5:200
pot <- function(delta) sapply(n, function(k) power.t.test(n = k, delta = delta, sd = 30)$power)
par_libro()
plot(n, pot(20), type = "l", lwd = 2, col = COL["verde"], ylim = c(0, 1), xlab = "Estudiantes por grupo", ylab = "Potencia")
lines(n, pot(15), lwd = 2, col = COL["azul"]); lines(n, pot(8), lwd = 2, col = COL["rojo"])
abline(h = 0.8, lty = 2)
legend("bottomright", c("Diferencia 20", "Diferencia 15", "Diferencia 8"), col = c(COL["verde"], COL["azul"], COL["rojo"]), lwd = 2, bty = "n")
