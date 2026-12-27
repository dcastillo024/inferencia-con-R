# Capítulo 5 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
notas241 <- subset(reg, Curso == "IS241" & EstadoNota %in% c("Aprobado", "Reprobado"))
n241   <- nrow(notas241)
rep241 <- sum(notas241$EstadoNota == "Reprobado")

# Caso de apertura: encuesta estudiantil
n_enc <- 267; x_enc <- 139
p_enc <- x_enc / n_enc
me_enc <- qnorm(0.975) * sqrt(p_enc * (1 - p_enc) / n_enc)

set.seed(2026)
mu <- 70; sigma <- 10; n <- 25; B <- 100
z <- qnorm(0.975)
medias <- replicate(B, mean(rnorm(n, mu, sigma)))
li <- medias - z * sigma / sqrt(n)
ls <- medias + z * sigma / sqrt(n)
contiene <- li <= mu & mu <= ls

par_libro()
plot(NA, xlim = range(li, ls), ylim = c(1, B), yaxt = "n",
     xlab = "Nota", ylab = "Muestra", main = "")
segments(li, 1:B, ls, 1:B, col = ifelse(contiene, COL["azul"], COL["rojo"]), lwd = 1.6)
points(medias, 1:B, pch = 16, cex = 0.4)
abline(v = mu, lty = 2, lwd = 1.5)
sum(contiene)

conf <- c(0.90, 0.95, 0.99)
data.frame(confianza = conf, z = round(qnorm(1 - (1 - conf) / 2), 3))

set.seed(41)
t_resp <- round(rnorm(36, 148, 12), 1)
xb51 <- mean(t_resp); sg51 <- 12; n51 <- 36
me51 <- qnorm(0.975) * sg51 / sqrt(n51)

ic_media_z <- function(x, sigma, conf = 0.95) {
  z  <- qnorm(1 - (1 - conf) / 2)
  me <- z * sigma / sqrt(length(x))
  c(media = mean(x), inferior = mean(x) - me, superior = mean(x) + me)
}
ic_media_z(t_resp, sigma = 12)

par_libro()
curve(dnorm(x), -4, 4, lwd = 2.5, col = "black", ylab = "Densidad", xlab = "t")
curve(dt(x, 2),  add = TRUE, lwd = 2, col = COL["rojo"])
curve(dt(x, 5),  add = TRUE, lwd = 2, col = COL["oro"])
curve(dt(x, 30), add = TRUE, lwd = 2, col = COL["azul"], lty = 2)
legend("topright", c("Normal", "t, gl = 2", "t, gl = 5", "t, gl = 30"),
       col = c("black", COL["rojo"], COL["oro"], COL["azul"]), lwd = 2, lty = c(1, 1, 1, 2), bty = "n")

gl <- c(4, 9, 19, 29, 99)
data.frame(gl, t_95 = round(qt(0.975, gl), 3), z_95 = round(qnorm(0.975), 3))

x52 <- sleep$extra[sleep$group == 1]
n52 <- length(x52); xb52 <- mean(x52); s52 <- sd(x52)
t52 <- qt(0.975, n52 - 1); me52 <- t52 * s52 / sqrt(n52)

x <- sleep$extra[sleep$group == 1]
t.test(x, conf.level = 0.95)$conf.int

temp <- airquality$Temp
length(temp)
t.test(temp)$conf.int
ic_media_z(temp, sigma = sd(temp))   # usando s como si fuera σ

xb54 <- mean(notas241$Nota); s54 <- sd(notas241$Nota)
ic54 <- t.test(notas241$Nota)$conf.int

notas <- notas241$Nota
t.test(notas)$conf.int
par_libro()
hist(notas, breaks = seq(0, 100, 5), col = COL["azul"], border = "white",
     main = "", xlab = "Nota final", ylab = "Frecuencia")

x <- sleep$extra[sleep$group == 1]
x_mal <- x; x_mal[x_mal == 3.4] <- 34
rbind(original = t.test(x)$conf.int, con_error = t.test(x_mal)$conf.int)

xo <- sleep$extra[sleep$group == 1]; xm <- xo; xm[xm == 3.4] <- 34
w_o <- diff(t.test(xo)$conf.int); w_m <- diff(t.test(xm)$conf.int)

cs_temp <- t.test(airquality$Temp, alternative = "less")$conf.int[2]

t.test(airquality$Temp, alternative = "less", conf.level = 0.95)$conf.int

cobertura <- function(p, n, metodo, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2); x <- 0:n; ph <- x / n
  if (metodo == "wald") {
    me <- z * sqrt(ph * (1 - ph) / n); li <- ph - me; ls <- ph + me
  } else {                                     # Wilson
    centro <- (ph + z^2 / (2 * n)) / (1 + z^2 / n)
    me <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
    li <- centro - me; ls <- centro + me
  }
  sum(dbinom(x, n, p)[li <= p & p <= ls])
}
ps <- seq(0.01, 0.99, by = 0.005)
cw <- sapply(ps, cobertura, n = 20, metodo = "wald")
cs <- sapply(ps, cobertura, n = 20, metodo = "wilson")
par_libro()
plot(ps, cw, type = "l", col = COL["rojo"], lwd = 1.6, ylim = c(0.5, 1),
     xlab = "Valor verdadero de p", ylab = "Cobertura real")
lines(ps, cs, col = COL["azul"], lwd = 1.6)
abline(h = 0.95, lty = 2)
legend("bottomright", c("Wald", "Wilson"), col = c(COL["rojo"], COL["azul"]), lwd = 2, bty = "n")

x55 <- sum(mtcars$am == 1); n55 <- nrow(mtcars); p55 <- x55 / n55
me55 <- qnorm(0.975) * sqrt(p55 * (1 - p55) / n55)
w55 <- prop.test(x55, n55, correct = FALSE)$conf.int
e55 <- binom.test(x55, n55)$conf.int

x <- sum(mtcars$am == 1); n <- nrow(mtcars)
prop.test(x, n, correct = FALSE)$conf.int   # Wilson
binom.test(x, n)$conf.int                   # exacto

p56 <- rep241 / n241
me56 <- qnorm(0.975) * sqrt(p56 * (1 - p56) / n241)
w56 <- prop.test(rep241, n241, correct = FALSE)$conf.int

n <- 200
3 / n                                                     # regla del tres
binom.test(0, n, alternative = "less")$conf.int[2]        # cota exacta

h <- trees$Height; n57 <- length(h); s57 <- sd(h)
ql <- qchisq(0.975, n57 - 1); qu <- qchisq(0.025, n57 - 1)
v_li <- (n57 - 1) * s57^2 / ql; v_ls <- (n57 - 1) * s57^2 / qu

ic_varianza <- function(x, conf = 0.95) {
  n <- length(x); a <- 1 - conf; s2 <- var(x)
  v <- c((n - 1) * s2 / qchisq(1 - a / 2, n - 1), (n - 1) * s2 / qchisq(a / 2, n - 1))
  rbind(varianza = v, desviacion = sqrt(v))
}
ic_varianza(trees$Height)

n <- 5:200; sigma <- 12
me <- function(conf) qnorm(1 - (1 - conf) / 2) * sigma / sqrt(n)
par_libro()
plot(n, me(0.99), type = "l", lwd = 2, col = COL["rojo"], ylim = c(0, 14),
     xlab = "Tamaño de muestra n", ylab = "Margen de error (ms)")
lines(n, me(0.95), lwd = 2, col = COL["azul"])
lines(n, me(0.90), lwd = 2, col = COL["oro"])
legend("topright", c("99 %", "95 %", "90 %"), col = c(COL["rojo"], COL["azul"], COL["oro"]), lwd = 2, bty = "n")

ceiling((qnorm(0.975) * 12 / 3)^2)            # media: σ = 12 ms, E = 3 ms
ceiling(qnorm(0.975)^2 * 0.5 * 0.5 / 0.03^2)  # proporción: E = 3 puntos
