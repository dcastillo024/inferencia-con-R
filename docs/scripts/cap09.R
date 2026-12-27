# Capítulo 9 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
isn <- reg[grepl("^IS", reg$Curso) & !is.na(reg$Nota) & reg$Nota > 0, ]
isn$periodo <- ifelse(isn$Ano >= 2024, "2024+", "Hasta 2023")
d_cohen <- function(x, y) { nx <- length(x); ny <- length(y)
  sp <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2)); (mean(x) - mean(y)) / sp }

set.seed(2026)
sim_w <- function(ve) mean(replicate(4000, { x <- rnorm(10, 0, 3); y <- rnorm(40, 0, 1); t.test(x, y, var.equal = ve)$p.value < 0.05 }))
w_comb <- sim_w(TRUE); w_welch <- sim_w(FALSE)

oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]; vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
tw <- t.test(oj, vc); tp <- t.test(oj, vc, var.equal = TRUE)

t.test(len ~ supp, data = ToothGrowth)

a <- isn$Nota[isn$periodo == "Hasta 2023"]; b <- isn$Nota[isn$periodo == "2024+"]
t92 <- t.test(b, a); d92 <- d_cohen(b, a)

par_libro()
boxplot(Nota ~ factor(periodo, levels = c("Hasta 2023", "2024+")), data = isn, col = c(COL["gris"], COL["azul"]),
        border = "grey30", outline = FALSE, xlab = "Período", ylab = "Nota", horizontal = FALSE)
points(1:2, tapply(isn$Nota, factor(isn$periodo, levels = c("Hasta 2023", "2024+")), mean), pch = 23, bg = COL["oro"], cex = 1.4)

g1 <- sleep$extra[sleep$group == 1]; g2 <- sleep$extra[sleep$group == 2]
tind <- t.test(g2, g1); tpar <- t.test(g2, g1, paired = TRUE)

par_libro()
plot(NA, xlim = c(0.7, 2.3), ylim = range(sleep$extra), xaxt = "n", xlab = "", ylab = "Horas adicionales de sueño")
axis(1, at = 1:2, labels = c("Medicamento 1", "Medicamento 2"))
segments(1, g1, 2, g2, col = ifelse(g2 > g1, COL["azul"], COL["rojo"]), lwd = 2)
points(rep(1, 10), g1, pch = 16, col = COL["gris"]); points(rep(2, 10), g2, pch = 16, col = COL["gris"])

t.test(extra ~ group, data = sleep)$p.value                 # como independientes: incorrecto
t.test(sleep$extra[sleep$group == 2], sleep$extra[sleep$group == 1], paired = TRUE)$p.value
cor(g1, g2)                                                  # alta correlación dentro de cada paciente

rep_tab <- table(isn$periodo, isn$Nota < 70)
x_r <- c(rep_tab["Hasta 2023", "TRUE"], rep_tab["2024+", "TRUE"]); n_r <- rowSums(rep_tab)[c("Hasta 2023", "2024+")]
pt94 <- prop.test(x_r, n_r); p_r <- x_r / n_r
rr94 <- p_r[2] / p_r[1]

tab <- table(isn$periodo, reprobada = isn$Nota < 70)
tab
prop.test(tab[, "TRUE"], rowSums(tab))

anual <- aggregate(cbind(rep = Nota < 70, n = 1) ~ Ano, data = subset(isn, Ano >= 2015), FUN = sum)
anual <- anual[anual$n >= 5, ]
w <- t(mapply(function(x, n) prop.test(x, n, correct = FALSE)$conf.int, anual$rep, anual$n))
par_libro()
plot(anual$Ano, 100 * anual$rep / anual$n, ylim = c(0, max(100 * w[, 2])), pch = 16, col = COL["azul"],
     xlab = "Año", ylab = "Reprobación (%)", type = "b")
segments(anual$Ano, 100 * w[, 1], anual$Ano, 100 * w[, 2], col = COL["azul"])
abline(v = 2023.5, lty = 2, col = COL["gris"])

vt <- var.test(oj, vc)

var.test(len ~ supp, data = ToothGrowth)

nab <- ceiling(power.prop.test(p1 = 0.30, p2 = 0.33, power = 0.8)$n)
nab2 <- ceiling(power.prop.test(p1 = 0.30, p2 = 0.36, power = 0.8)$n)

power.prop.test(p1 = 0.30, p2 = 0.33, power = 0.8)

set.seed(2026)
n <- 3800
grupo <- sample(rep(c("A", "B"), each = n))                 # asignación aleatoria
completa <- rbinom(2 * n, 1, ifelse(grupo == "A", 0.30, 0.325))   # efecto real: 2,5 puntos
tab <- table(grupo, completa)
tab
res <- prop.test(tab[, "1"], rowSums(tab))
round(c(p_A = tab["A", "1"] / n, p_B = tab["B", "1"] / n, valor_p = res$p.value), 4)
round(-res$conf.int, 4)                                     # IC para p_B - p_A

set.seed(2026); n <- 3800; grupo <- sample(rep(c("A", "B"), each = n))
completa <- rbinom(2 * n, 1, ifelse(grupo == "A", 0.30, 0.325)); tab7 <- table(grupo, completa)
r7 <- prop.test(tab7[, "1"], rowSums(tab7)); ci7 <- sort(-r7$conf.int); pA <- tab7["A", "1"] / n; pB <- tab7["B", "1"] / n

par(mfrow = c(1, 3)); par_libro()
for (dd in c(0.2, 0.5, 0.8)) {
  curve(dnorm(x), -3.5, 4.3, lwd = 2, col = COL["gris"], xlab = "", ylab = "", main = paste("d =", sub("\\.", ",", dd)), yaxt = "n")
  curve(dnorm(x, dd), add = TRUE, lwd = 2, col = COL["azul"])
}

d_cohen <- function(x, y) {
  nx <- length(x); ny <- length(y)
  sp <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2))
  (mean(x) - mean(y)) / sp
}
d_cohen(oj, vc)                                             # ToothGrowth
d_cohen(isn$Nota[isn$periodo == "2024+"], isn$Nota[isn$periodo == "Hasta 2023"])

dr <- p_r[1] - p_r[2]; nnt <- 1 / dr
or <- (p_r[2] / (1 - p_r[2])) / (p_r[1] / (1 - p_r[1]))

set.seed(2026)
sims <- t(replicate(5000, { x <- rnorm(15, 0.3); y <- rnorm(15); c(d = mean(x) - mean(y), p = t.test(x, y)$p.value) }))
sig <- sims[, "p"] < 0.05

par_libro()
hist(sims[, "d"], breaks = 50, col = COL["gris"], border = "white", main = "", xlab = "Diferencia estimada", ylab = "Número de estudios")
hist(sims[sig, "d"], breaks = 50, col = COL["azul"], border = "white", add = TRUE)
abline(v = 0.3, lty = 2, lwd = 2, col = COL["rojo"])

est <- c(9, 1.2, 6, 0.4); li <- c(6, 0.6, -2, -1.5); ls <- c(12, 1.8, 14, 2.3)
par_libro()
plot(est, 4:1, xlim = c(-4, 16), ylim = c(0.5, 4.5), pch = 16, cex = 1.3, col = COL["azul"], yaxt = "n", xlab = "Diferencia estimada (puntos)", ylab = "")
segments(li, 4:1, ls, 4:1, lwd = 3, col = COL["azul"])
axis(2, at = 4:1, labels = c("A", "B", "C", "D"), las = 1)
abline(v = 0, lwd = 1.5); abline(v = 5, lty = 2, col = COL["rojo"], lwd = 1.5)
