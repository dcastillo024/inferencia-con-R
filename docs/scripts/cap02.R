# Capítulo 2 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
carreras <- c("TEO", "EDUC", "ADMN", "ENFE", "PSIC", "ING")
pob <- subset(reg, Ano >= 2015 & EstadoNota %in% c("Aprobado", "Reprobado") & Nota > 0 & Codigo_carrera %in% carreras)
pob$Carrera <- factor(pob$Codigo_carrera, levels = carreras)
pob$Seccion <- paste(pob$Curso, pob$Ano, pob$Periodo, pob$Grupo)
N <- nrow(pob); mu <- mean(pob$Nota); sigma <- sd(pob$Nota)

set.seed(2026)
idx <- sample(nrow(pob), size = 400)          # MAS sin reposición
muestra <- pob[idx, ]
mean(muestra$Nota)                            # estimación de μ
mean(pob$Nota)                                # valor verdadero (solo lo conocemos aquí)

set.seed(2026)
medias_mas <- replicate(2000, mean(sample(pob$Nota, 400)))
ee_mas <- sd(medias_mas)

set.seed(2026)
medias <- replicate(2000, mean(sample(pob$Nota, 400)))
par_libro()
hist(medias, breaks = 40, col = COL["azul"], border = "white", main = "",
     xlab = "Media muestral", ylab = "Frecuencia")
abline(v = mean(pob$Nota), lwd = 2.5, col = COL["oro"])
sd(medias)

sistematico <- function(N, n) {
  k <- floor(N / n)
  inicio <- sample(1:k, 1)
  seq(inicio, by = k, length.out = n)
}
set.seed(2026)
idx <- sistematico(nrow(pob), 400)
head(idx)
mean(pob$Nota[idx])

set.seed(2026)
orden_nota <- sort(pob$Nota)                       # lista ordenada por la propia nota (caso extremo)
orden_azar <- sample(pob$Nota)                     # lista en orden aleatorio
k <- floor(nrow(pob) / 400)
sist <- function(v) { i <- sample(1:k, 1); mean(v[seq(i, by = k, length.out = 400)]) }
c(sistematico_ordenada = sd(replicate(2000, sist(orden_nota))),
  sistematico_azar     = sd(replicate(2000, sist(orden_azar))),
  MAS                  = sd(replicate(2000, mean(sample(pob$Nota, 400)))))

temp <- as.numeric(nottem)
sist <- sapply(1:12, function(i) mean(temp[seq(i, by = 12, length.out = 20)]))
set.seed(2026)
mas  <- replicate(2000, mean(sample(temp, 20)))
par_libro()
boxplot(list(Sistemático = sist, MAS = mas), col = c(COL["rojo"], COL["azul"]),
        horizontal = TRUE, ylab = "", xlab = "Estimación de la temperatura media (°F)")
abline(v = mean(temp), lwd = 2, col = COL["oro"])
round(range(sist), 1)

est <- aggregate(Nota ~ Carrera, data = pob, FUN = function(x) c(N = length(x), media = mean(x), S = sd(x)))
est <- data.frame(Carrera = est$Carrera, est$Nota)
n <- 400
est$W         <- est$N / sum(est$N)
est$n_prop    <- round(n * est$W)
est$n_neyman  <- round(n * est$N * est$S / sum(est$N * est$S))
est$media <- round(est$media, 2); est$S <- round(est$S, 2); est$W <- round(est$W, 3)
est

e2 <- aggregate(Nota ~ Carrera, data = pob, FUN = function(x) c(N = length(x), S = sd(x), m = mean(x)))
e2 <- data.frame(Carrera = e2$Carrera, e2$Nota)
ing <- e2[e2$Carrera == "ING", ]
np_ing <- round(400 * ing$N / sum(e2$N)); nn_ing <- round(400 * ing$N * ing$S / sum(e2$N * e2$S))

mas_est <- function() mean(sample(pob$Nota, 400))
strat_est <- function(nh) {
  m <- sapply(seq_along(carreras), function(h) mean(sample(pob$Nota[pob$Carrera == carreras[h]], nh[h])))
  sum(e2$N / sum(e2$N) * m)
}
nprop <- round(400 * e2$N / sum(e2$N)); nney <- round(400 * e2$N * e2$S / sum(e2$N * e2$S))
set.seed(2026)
r_mas  <- replicate(2000, mas_est())
r_prop <- replicate(2000, strat_est(nprop))
r_ney  <- replicate(2000, strat_est(nney))
ee <- c(MAS = sd(r_mas), Proporcional = sd(r_prop), Neyman = sd(r_ney))

par_libro()
boxplot(list(MAS = r_mas, Proporcional = r_prop, Neyman = r_ney),
        col = c(COL["gris"], COL["azul"], COL["verde"]), ylab = "Estimación de la nota media")
abline(h = mean(pob$Nota), lwd = 2, col = COL["oro"])
round(ee, 4)

set.seed(2026)
ir_mas <- replicate(2000, mean(sample(iris$Sepal.Length, 30)))
ir_est <- replicate(2000, mean(sapply(split(iris$Sepal.Length, iris$Species), function(v) mean(sample(v, 10)))))
r2_iris <- summary(lm(Sepal.Length ~ Species, data = iris))$r.squared

set.seed(2026)
nh <- round(400 * table(pob$Carrera) / nrow(pob))           # afijación proporcional
ph <- sapply(names(nh), function(h) mean(sample(pob$Nota[pob$Carrera == h], nh[h]) < 70))
W  <- as.numeric(table(pob$Carrera) / nrow(pob))
p_st  <- sum(W * ph)
ee_st <- sqrt(sum(W^2 * ph * (1 - ph) / nh))
round(c(estimacion = p_st, error_est = ee_st, verdadera = mean(pob$Nota < 70)), 4)

set.seed(2026)
nh_ <- round(400 * table(pob$Carrera) / nrow(pob))
ph_ <- sapply(names(nh_), function(h) mean(sample(pob$Nota[pob$Carrera == h], nh_[h]) < 70))
W_ <- as.numeric(table(pob$Carrera) / nrow(pob)); pst_ <- sum(W_ * ph_); ee_ <- sqrt(sum(W_^2 * ph_ * (1 - ph_) / nh_))

set.seed(2026)
nh_sobre <- c(TEO = 70, EDUC = 70, ADMN = 60, ENFE = 50, PSIC = 50, ING = 100)
Nh <- table(pob$Carrera)[carreras]
ms <- do.call(rbind, lapply(carreras, function(h) data.frame(Carrera = h, Nota = sample(pob$Nota[pob$Carrera == h], nh_sobre[h]))))
ms$w <- as.numeric(Nh[ms$Carrera] / nh_sobre[ms$Carrera])
m_sin <- mean(ms$Nota); m_con <- weighted.mean(ms$Nota, ms$w)

pesos <- table(pob$Carrera)[ms$Carrera] / table(ms$Carrera)[ms$Carrera]
c(sin_pesos = mean(ms$Nota), con_pesos = weighted.mean(ms$Nota, as.numeric(pesos)), verdadera = mean(pob$Nota))

set.seed(7)
grandes <- names(which(table(pob$Seccion) >= 15))
sel <- sample(grandes, 15)
d <- droplevels(subset(pob, Seccion %in% sel))
orden <- names(sort(tapply(d$Nota, d$Seccion, median)))
par_libro()
boxplot(Nota ~ factor(Seccion, levels = orden), data = d, col = COL["azul"], names = 1:15,
        xlab = "Sección (ordenadas por mediana)", ylab = "Nota")

secs <- split(pob$Nota, pob$Seccion)
tam_sec <- sapply(secs, length)
m_sec <- round(400 / mean(tam_sec))
set.seed(2026)
r_cong <- replicate(2000, { s <- sample(length(secs), m_sec); mean(unlist(secs[s])) })
n_cong <- m_sec * mean(tam_sec)
deff <- var(r_cong) / (sigma^2 / n_cong)

secciones <- split(pob$Nota, pob$Seccion)     # cada sección es un conglomerado
length(secciones); mean(lengths(secciones))   # número y tamaño medio
set.seed(2026)
elegidas <- sample(length(secciones), 47)     # 47 secciones ≈ 400 notas
x <- unlist(secciones[elegidas])
c(n = length(x), media = mean(x))

prob_resp <- plogis(-6 + 0.07 * pob$Nota)    # mejores notas, más probable responder
set.seed(2026)
vol <- function(n_obj) { r <- rbinom(N, 1, prob_resp) == 1; mean(sample(pob$Nota[r], n_obj)) }
r_vol <- sapply(c(100, 400, 1600, 6400), function(k) replicate(300, vol(k)))

par_libro()
boxplot(r_vol, names = c(100, 400, 1600, 6400), col = COL["rojo"],
        xlab = "Tamaño de la encuesta de voluntarios", ylab = "Estimación de la nota media",
        ylim = range(c(r_vol, mu)))
abline(h = mu, lwd = 2.5, col = COL["oro"])

set.seed(2026)
cuota <- round(400 * table(pob$Carrera) / nrow(pob))
p_resp <- plogis(-6 + 0.07 * pob$Nota)
por_cuotas <- replicate(300, {
  resp <- rbinom(nrow(pob), 1, p_resp) == 1
  mean(unlist(lapply(names(cuota), function(h) sample(pob$Nota[resp & pob$Carrera == h], cuota[h]))))
})
estratif <- replicate(300, mean(unlist(lapply(names(cuota), function(h) sample(pob$Nota[pob$Carrera == h], cuota[h])))))
par_libro()
boxplot(list(Cuotas = por_cuotas, Estratificado = estratif), col = c(COL["rojo"], COL["azul"]),
        horizontal = TRUE, xlab = "Estimación de la nota media", ylim = range(c(por_cuotas, estratif, mean(pob$Nota))))
abline(v = mean(pob$Nota), lwd = 2.5, col = COL["oro"])
