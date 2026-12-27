# Capítulo 12 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
is241 <- reg[reg$Curso == "IS241" & !is.na(reg$Nota) & reg$Nota > 0, ]
antes <- is241$Nota[is241$Ano < 2020]; desde <- is241$Nota[is241$Ano >= 2020]
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))

pre <- c(212, 198, 225, 205, 190, 218, 201, 230, 195, 208, 214, 203)
post <- c(205, 192, 214, 199, 186, 210, 196, 219, 190, 201, 1180, 1450)
dif <- post - pre
tp <- t.test(post, pre, paired = TRUE); wp <- wilcox.test(post, pre, paired = TRUE, exact = FALSE)
sp <- binom.test(sum(dif < 0), sum(dif != 0))

par_libro()
plot(dif, 1:12, pch = 16, col = ifelse(dif > 0, COL["rojo"], COL["azul"]), xlab = "Diferencia (ms)", ylab = "Servidor", yaxt = "n")
axis(2, at = 1:12, labels = 1:12, cex.axis = 0.7)
abline(v = 0, lty = 3); abline(v = mean(dif), col = COL["rojo"], lwd = 2); abline(v = median(dif), col = COL["azul"], lwd = 2)

set.seed(2026)
pot <- function(gen, d, n = 15, B = 3000) rowMeans(replicate(B, { x <- gen(n) + d
  c(t = t.test(x)$p.value < 0.05, w = wilcox.test(x, exact = FALSE)$p.value < 0.05) }))
pw_n <- pot(rnorm, 0.7); pw_t <- pot(function(n) rt(n, 2), 0.7); pw_e <- pot(function(n) rexp(n) - log(2), 0.7)

d <- dif; r <- rank(abs(d)); V <- sum(r[d > 0])

pre  <- c(212, 198, 225, 205, 190, 218, 201, 230, 195, 208, 214, 203)
post <- c(205, 192, 214, 199, 186, 210, 196, 219, 190, 201, 1180, 1450)
t.test(post, pre, paired = TRUE)$p.value
binom.test(sum(post < pre), length(pre))$p.value                  # prueba del signo
wilcox.test(post, pre, paired = TRUE, exact = FALSE)$p.value     # rangos con signo

presencial <- c(4, 5, 3, 4, 4, 5, 2, 4, 3, 5, 4, 4, 3, 5, 4)
virtual <- c(3, 2, 4, 3, 2, 3, 1, 3, 4, 2, 3, 3, 2, 4)
mw <- wilcox.test(presencial, virtual, exact = FALSE)
ps <- mw$statistic / (length(presencial) * length(virtual))

presencial <- c(4, 5, 3, 4, 4, 5, 2, 4, 3, 5, 4, 4, 3, 5, 4)
virtual    <- c(3, 2, 4, 3, 2, 3, 1, 3, 4, 2, 3, 3, 2, 4)
wilcox.test(presencial, virtual, exact = FALSE)

tsat <- rbind(Presencial = table(factor(presencial, 1:5)), Virtual = table(factor(virtual, 1:5)))
par_libro()
barplot(100 * prop.table(tsat, 1), beside = TRUE, col = c(COL["azul"], COL["oro"]), border = NA,
        xlab = "Respuesta (1 = muy insatisfecho, 5 = muy satisfecho)", ylab = "Porcentaje")
legend("topleft", c("Presencial", "Virtual"), fill = c(COL["azul"], COL["oro"]), bty = "n")

mw2 <- wilcox.test(desde, antes, conf.int = TRUE, exact = FALSE); tt2 <- t.test(desde, antes)
ps2 <- mw2$statistic / (length(desde) * length(antes))

mod3 <- list(Presencial = presencial, Virtual = virtual, Híbrida = c(4, 3, 4, 3, 5, 4, 3, 3, 4, 2, 4, 3))
kw <- kruskal.test(mod3); rm3 <- sapply(split(rank(unlist(mod3)), rep(names(mod3), lengths(mod3))), mean)

hibrida <- c(4, 3, 4, 3, 5, 4, 3, 3, 4, 2, 4, 3)
satisf <- c(presencial, virtual, hibrida)
modalidad <- factor(rep(c("Presencial", "Virtual", "Híbrida"), c(15, 14, 12)))
kruskal.test(satisf ~ modalidad)
pairwise.wilcox.test(satisf, modalidad, p.adjust.method = "holm", exact = FALSE)

aq <- na.omit(airquality[, c("Ozone", "Temp")])
par_libro()
plot(aq$Temp, aq$Ozone, pch = 16, col = adjustcolor(COL["azul"], 0.6), xlab = "Temperatura (°F)", ylab = "Ozono (ppb)")

cp <- cor(aq$Temp, aq$Ozone); cs <- cor(aq$Temp, aq$Ozone, method = "spearman")
aq2 <- rbind(aq, data.frame(Ozone = 300, Temp = 60))
cp2 <- cor(aq2$Temp, aq2$Ozone); cs2 <- cor(aq2$Temp, aq2$Ozone, method = "spearman")
ia <- reg[grepl("^IS", reg$Curso) & !is.na(reg$Nota) & reg$Nota > 0 & reg$Ano >= 2015 & reg$Ano <= 2025, ]
ra <- tapply(ia$Nota < 70, ia$Ano, mean); ctr <- suppressWarnings(cor.test(as.numeric(names(ra)), ra, method = "spearman"))

set.seed(2026)
ent <- round(c(rexp(22, 1 / 2.2), 9.5, 12.8), 1)
bm <- replicate(10000, median(sample(ent, replace = TRUE)))
icb <- quantile(bm, c(0.025, 0.975)); tci <- t.test(ent)$conf.int

set.seed(2026)
entrega <- round(c(rexp(22, 1 / 2.2), 9.5, 12.8), 1)
B <- 10000
med_boot <- replicate(B, median(sample(entrega, replace = TRUE)))
quantile(med_boot, c(0.025, 0.975))       # intervalo percentil del 95 %

par_libro()
hist(bm, breaks = 40, col = COL["azul"], border = "white", main = "", xlab = "Mediana bootstrap (días)", ylab = "Frecuencia")
abline(v = icb, lty = 2, lwd = 2, col = COL["rojo"])

set.seed(2026)
dif_med <- replicate(5000, median(sample(desde, replace = TRUE)) - median(sample(antes, replace = TRUE)))
quantile(dif_med, c(0.025, 0.975))

set.seed(2026)
dif_med <- replicate(5000, median(sample(desde, replace = TRUE)) - median(sample(antes, replace = TRUE)))
icdm <- quantile(dif_med, c(0.025, 0.975))

set.seed(2026)
cob <- sapply(c(10, 30, 100), function(n) mean(replicate(400, {
  x <- rexp(n); b <- replicate(500, median(sample(x, replace = TRUE)))
  q <- quantile(b, c(0.025, 0.975)); q[1] <= log(2) & log(2) <= q[2] })))

set.seed(2026)
dsd <- replicate(5000, sd(sample(is241$Nota, replace = TRUE))); icsd <- quantile(dsd, c(0.025, 0.975))

perm_test <- function(x, y, estad = function(a, b) mean(a) - mean(b), B = 10000) {
  obs <- estad(x, y)
  todo <- c(x, y); n1 <- length(x)
  sim <- replicate(B, { i <- sample(length(todo), n1); estad(todo[i], todo[-i]) })
  list(observado = obs, valor_p = mean(abs(sim) >= abs(obs)), sim = sim)
}
set.seed(2026)
pm <- perm_test(desde, antes)
c(diferencia = pm$observado, valor_p = pm$valor_p)
pmed <- perm_test(desde, antes, estad = function(a, b) median(a) - median(b))
c(diferencia_medianas = pmed$observado, valor_p = pmed$valor_p)

perm_test <- function(x, y, estad = function(a, b) mean(a) - mean(b), B = 10000) {
  obs <- estad(x, y); todo <- c(x, y); n1 <- length(x)
  sim <- replicate(B, { i <- sample(length(todo), n1); estad(todo[i], todo[-i]) })
  list(observado = obs, valor_p = mean(abs(sim) >= abs(obs)), sim = sim) }
set.seed(2026); pm <- perm_test(desde, antes); pmed <- perm_test(desde, antes, estad = function(a, b) median(a) - median(b))

par_libro()
hist(pm$sim, breaks = 50, col = COL["gris"], border = "white", main = "", xlab = "Diferencia de medias bajo H₀", ylab = "Frecuencia")
abline(v = pm$observado, col = COL["rojo"], lwd = 2); abline(v = -pm$observado, col = COL["rojo"], lwd = 2, lty = 2)

signos <- as.matrix(expand.grid(rep(list(c(-1, 1)), 12)))   # las 4096 combinaciones
dif <- post - pre
med_perm <- apply(signos, 1, function(s) median(s * abs(dif)))
mean(abs(med_perm) >= abs(median(dif)))                      # valor p exacto para la mediana

signos <- as.matrix(expand.grid(rep(list(c(-1, 1)), 12)))
med_perm <- apply(signos, 1, function(s) median(s * abs(dif))); ppar <- mean(abs(med_perm) >= abs(median(dif)))
