# Capítulo 11 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)
prog <- reg[reg$Curso %in% c("IS122", "IS233", "IS244", "IS235") & reg$Ano >= 2015 & reg$Ano <= 2025 & !is.na(reg$Nota) & reg$Nota > 0, ]
prog$Curso <- factor(prog$Curso, levels = c("IS122", "IS233", "IS244", "IS235"),
                     labels = c("Prog. I", "Prog. II", "Prog. III", "Estr. datos"))
eta2 <- function(m) { s <- summary(m)[[1]]; s[1, "Sum Sq"] / sum(s[, "Sum Sq"]) }
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))

set.seed(2026)
sim_k <- function(k, n = 25, B = 3000) mean(replicate(B, {
  y <- rnorm(k * n); g <- factor(rep(1:k, each = n))
  any(pairwise.t.test(y, g, p.adjust.method = "none")$p.value < 0.05, na.rm = TRUE) }))
fp <- sapply(c(2, 3, 4, 6, 8), sim_k)
set.seed(2026)
fpa <- mean(replicate(3000, { y <- rnorm(100); g <- factor(rep(1:4, each = 25)); summary(aov(y ~ g))[[1]][1, 5] < 0.05 }))

set.seed(3)
medias <- c(74, 78, 71, 80); g <- rep(1:4, each = 25)
y1 <- medias[g] + rnorm(100, 0, 2); y1 <- y1 - ave(y1, g) + medias[g]
y2 <- medias[g] + rnorm(100, 0, 14); y2 <- y2 - ave(y2, g) + medias[g]
par(mfrow = c(1, 2)); par_libro()
for (y in list(y1, y2)) {
  stripchart(y ~ g, vertical = TRUE, method = "jitter", pch = 16, cex = 0.6, col = adjustcolor(COL["azul"], 0.6),
             ylim = c(35, 115), group.names = c("A", "B", "C", "D"), xlab = "Sección", ylab = "Nota")
  points(1:4, medias, pch = 23, bg = COL["oro"], cex = 1.5)
}

cfg <- list(A = c(120, 135, 128, 142, 125), B = c(110, 118, 105, 122, 115), C = c(138, 150, 145, 132, 140))
yy <- unlist(cfg); gg <- factor(rep(names(cfg), each = 5))
mi <- sapply(cfg, mean); mg <- mean(yy)
sce <- sum(5 * (mi - mg)^2); scd <- sum((yy - mi[gg])^2); sct <- sum((yy - mg)^2)
F111 <- (sce / 2) / (scd / 12); p111 <- 1 - pf(F111, 2, 12)

tiempo <- c(120, 135, 128, 142, 125, 110, 118, 105, 122, 115, 138, 150, 145, 132, 140)
config <- factor(rep(c("A", "B", "C"), each = 5))
modelo <- aov(tiempo ~ config)
summary(modelo)

par_libro()
curve(df(x, 2, 12), 0, 8, lwd = 2, col = COL["azul"], xlab = "F", ylab = "Densidad")
xs <- seq(qf(0.95, 2, 12), 8, length.out = 100)
polygon(c(xs[1], xs, 8), c(0, df(xs, 2, 12), 0), col = adjustcolor(COL["rojo"], 0.5), border = NA)

dos <- subset(PlantGrowth, group != "trt2")
t.test(weight ~ group, data = dos, var.equal = TRUE)$statistic^2
summary(aov(weight ~ group, data = dos))[[1]][1, "F value"]

m0 <- lm(tiempo ~ 1)          # una sola media
m1 <- lm(tiempo ~ config)     # una media por configuración
anova(m0, m1)

m112 <- aov(Nota ~ Curso, data = prog); s112 <- summary(m112)[[1]]
desc <- aggregate(Nota ~ Curso, data = prog, FUN = function(x) c(n = length(x), media = mean(x), de = sd(x)))
desc <- do.call(data.frame, desc)

modelo_prog <- aov(Nota ~ Curso, data = prog)
summary(modelo_prog)

par(mfrow = c(1, 2)); par_libro()
boxplot(Nota ~ Curso, data = prog, col = adjustcolor(COL["azul"], 0.4), border = "grey30", xlab = "", ylab = "Nota", cex.axis = 0.75)
qqnorm(residuals(modelo_prog), pch = 16, cex = 0.5, col = COL["azul"], main = "", xlab = "Cuantiles teóricos", ylab = "Residuos")
qqline(residuals(modelo_prog), col = COL["rojo"], lwd = 2)

sds <- tapply(prog$Nota, prog$Curso, sd); razon_sd <- max(sds) / min(sds)
bt <- bartlett.test(Nota ~ Curso, data = prog)

oneway.test(Nota ~ Curso, data = prog)

w112 <- oneway.test(Nota ~ Curso, data = prog); k112 <- kruskal.test(Nota ~ Curso, data = prog)
set.seed(2026)
sim_h <- function(welch) mean(replicate(3000, {
  n <- c(10, 20, 30, 40); s <- c(4, 2, 1.5, 1); y <- unlist(mapply(function(n, s) rnorm(n, 0, s), n, s)); g <- factor(rep(1:4, n))
  if (welch) oneway.test(y ~ g)$p.value < 0.05 else summary(aov(y ~ g))[[1]][1, 5] < 0.05 }))
h_cl <- sim_h(FALSE); h_w <- sim_h(TRUE)

par(mfrow = c(1, 2)); par_libro()
boxplot(count ~ spray, data = InsectSprays, col = adjustcolor(COL["azul"], 0.4), xlab = "Insecticida", ylab = "Conteo")
boxplot(sqrt(count) ~ spray, data = InsectSprays, col = adjustcolor(COL["oro"], 0.5), xlab = "Insecticida", ylab = "Raíz del conteo")

r_or <- with(InsectSprays, max(tapply(count, spray, sd)) / min(tapply(count, spray, sd)))
r_sq <- with(InsectSprays, max(tapply(sqrt(count), spray, sd)) / min(tapply(sqrt(count), spray, sd)))

TukeyHSD(modelo)

tk1 <- TukeyHSD(aov(tiempo ~ config))$config
tk2 <- TukeyHSD(m112)$Curso

TukeyHSD(modelo_prog)

par_libro(); par(mar = c(4.2, 9, 1, 1))
d <- tk2[, "diff"]; y <- seq_along(d)
plot(d, y, xlim = range(tk2[, c("lwr", "upr")]), pch = 16, yaxt = "n", ylab = "", xlab = "Diferencia de medias (puntos)", col = COL["azul"])
segments(tk2[, "lwr"], y, tk2[, "upr"], y, lwd = 2, col = ifelse(tk2[, "p adj"] < 0.05, COL["rojo"], COL["gris"]))
axis(2, at = y, labels = rownames(tk2), las = 1, cex.axis = 0.75); abline(v = 0, lty = 2)

pairwise.t.test(prog$Nota, prog$Curso, p.adjust.method = "holm", pool.sd = FALSE)

pt <- pairwise.t.test(PlantGrowth$weight, PlantGrowth$group, p.adjust.method = "holm")
pt$p.value[, "ctrl"]          # cada tratamiento frente al control

ptc <- pairwise.t.test(PlantGrowth$weight, PlantGrowth$group, p.adjust.method = "holm")$p.value[, "ctrl"]

eta2 <- function(m) { s <- summary(m)[[1]]; s[1, "Sum Sq"] / sum(s[, "Sum Sq"]) }
c(servidores = eta2(modelo), programacion = eta2(modelo_prog))

e_srv <- eta2(aov(tiempo ~ config)); e_prog <- eta2(m112)

car <- reg[reg$Ano >= 2015 & reg$Ano <= 2025 & !is.na(reg$Nota) & reg$Nota > 0 & reg$carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"), ]
mc <- aov(Nota ~ carrera, data = car); sc <- summary(mc)[[1]]; ec <- eta2(mc)
mcar <- sort(tapply(car$Nota, car$carrera, mean))

tg <- ToothGrowth; tg$dose <- factor(tg$dose)
modelo2 <- aov(len ~ supp * dose, data = tg)
summary(modelo2)

tg <- ToothGrowth; tg$dose <- factor(tg$dose)
s2 <- summary(aov(len ~ supp * dose, data = tg))[[1]]; rownames(s2) <- trimws(rownames(s2))
mm <- with(tg, tapply(len, list(supp, dose), mean))

par_libro()
interaction.plot(tg$dose, tg$supp, tg$len, type = "b", pch = c(16, 17), col = c(COL["oro"], COL["azul"]), lwd = 2,
                 xlab = "Dosis (mg/día)", ylab = "Longitud media", trace.label = "Forma", legend = TRUE)
