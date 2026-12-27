# Capítulo 14 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))
# Curso simulado de 200 estudiantes (datos hipotéticos)
set.seed(14); n <- 200
admision <- round(rnorm(n, 600, 80))
labs <- round(pmin(100, pmax(20, 70 + 0.12 * (admision - 600) + rnorm(n, 0, 14))))
asistencia <- round(pmin(100, pmax(40, 50 + 0.4 * labs + rnorm(n, 0, 9))))
carrera <- factor(sample(c("Administración", "Sistemas"), n, TRUE))
nota <- round(pmin(100, pmax(20, 16 + 0.005 * admision + 0.40 * asistencia + 0.38 * labs + ifelse(carrera == "Sistemas", -3, 0) + rnorm(n, 0, 8))))
est <- data.frame(nota, admision, asistencia, labs, carrera, aprobado = as.integer(nota >= 70))
# Registro: notas con estado final de cursos IS
isr <- reg[grepl("^IS", reg$Curso) & reg$Ano >= 2015 & reg$Ano <= 2025 & reg$EstadoNota %in% c("Aprobado", "Reprobado") & reg$Periodo <= 3, ]
isr$reprobo <- as.integer(isr$EstadoNota == "Reprobado")
isr$anio_curso <- factor(substr(isr$Curso, 3, 3)); isr$cuatrimestre <- factor(isr$Periodo); isr$desde2020 <- as.integer(isr$Ano >= 2020)
vif_manual <- function(datos) sapply(names(datos), function(v) 1 / (1 - summary(lm(datos[[v]] ~ ., data = datos[setdiff(names(datos), v)]))$r.squared))

ms <- lm(nota ~ admision, data = est); mm <- lm(nota ~ admision + asistencia + labs, data = est)
cs <- coef(summary(ms)); cm <- coef(summary(mm)); r <- cor(est[, c("nota", "admision", "asistencia", "labs")])

modelo <- lm(nota ~ admision + asistencia + labs, data = est)
summary(modelo)

par(cex.axis = 0.75, las = 1)
pairs(est[, c("admision", "labs", "asistencia", "nota")], pch = 16, cex = 0.4, col = adjustcolor(COL["azul"], 0.5),
      labels = c("Admisión", "Laboratorios", "Asistencia", "Nota"))

cmm <- coef(mm)

r_nota <- resid(lm(nota ~ asistencia + labs, data = est))
r_adm  <- resid(lm(admision ~ asistencia + labs, data = est))
coef(lm(r_nota ~ r_adm))[2]              # coincide con el coeficiente parcial
coef(lm(nota ~ admision + asistencia + labs, data = est))["admision"]

r_nota <- resid(lm(nota ~ asistencia + labs, data = est)); r_adm <- resid(lm(admision ~ asistencia + labs, data = est))
par_libro()
plot(r_adm, r_nota, pch = 16, col = adjustcolor(COL["azul"], 0.5), xlab = "Examen de admisión (residuos)", ylab = "Nota (residuos)")
abline(lm(r_nota ~ r_adm), col = COL["rojo"], lwd = 2); abline(h = 0, lty = 3)

set.seed(5)
ruido <- as.data.frame(matrix(rnorm(n * 10), n, 10)); est_r <- cbind(est, ruido)
mr <- lm(nota ~ admision + asistencia + labs + V1 + V2 + V3 + V4 + V5 + V6 + V7 + V8 + V9 + V10, data = est_r)

reducido <- lm(nota ~ admision, data = est)
completo <- lm(nota ~ admision + asistencia + labs, data = est)
anova(reducido, completo)

an <- anova(ms, mm)

par(mfrow = c(1, 2)); par_libro()
plot(fitted(mm), resid(mm), pch = 16, col = adjustcolor(COL["azul"], 0.5), xlab = "Valores ajustados", ylab = "Residuos"); abline(h = 0, lty = 2)
plot(est$asistencia, resid(mm), pch = 16, col = adjustcolor(COL["azul"], 0.5), xlab = "Asistencia (%)", ylab = "Residuos"); abline(h = 0, lty = 2)

modelo_c <- lm(nota ~ asistencia + labs + carrera, data = est)
coef(summary(modelo_c))

mc <- lm(nota ~ asistencia + labs + carrera, data = est); cc <- coef(summary(mc)); ccc <- confint(mc)

modelo_i <- lm(nota ~ asistencia * carrera + labs, data = est)
coef(summary(modelo_i))

mi <- lm(nota ~ asistencia * carrera + labs, data = est); ci <- coef(summary(mi))

vif_manual <- function(datos) sapply(names(datos), function(v)
  1 / (1 - summary(lm(datos[[v]] ~ ., data = datos[setdiff(names(datos), v)]))$r.squared))
vif_manual(est[, c("admision", "asistencia", "labs")])
vif_manual(mtcars[, c("disp", "hp", "wt", "cyl")])

v1 <- vif_manual(est[, c("admision", "asistencia", "labs")]); v2 <- vif_manual(mtcars[, c("disp", "hp", "wt", "cyl")])
mt1 <- coef(summary(lm(mpg ~ disp, data = mtcars))); mt4 <- coef(summary(lm(mpg ~ disp + hp + wt + cyl, data = mtcars)))

completo <- lm(nota ~ admision + asistencia + labs + carrera, data = est)
seleccionado <- step(completo, trace = 0)
formula(seleccionado)

sel <- step(lm(nota ~ admision + asistencia + labs + carrera, data = est), trace = 0)
set.seed(2026)
idx <- sample(n, 140); ent <- est[idx, ]; pru <- est[-idx, ]
recm <- function(m) sqrt(mean((pru$nota - predict(m, pru))^2))
mods <- list(`Solo examen` = lm(nota ~ admision, ent), `Asistencia + labs` = lm(nota ~ asistencia + labs, ent),
             `Seleccionado por AIC` = lm(formula(sel), ent), `Completo + 10 ruido` = lm(nota ~ admision + asistencia + labs + carrera + V1 + V2 + V3 + V4 + V5 + V6 + V7 + V8 + V9 + V10, data = est_r[idx, ]))
rec <- c(sapply(mods[1:3], recm), sqrt(mean((est_r$nota[-idx] - predict(mods[[4]], est_r[-idx, ]))^2)))
r2e <- sapply(mods, function(m) summary(m)$r.squared)

cv_recm <- function(formula, datos, k = 10, semilla = 2026) {
  set.seed(semilla)
  grupo <- sample(rep(1:k, length.out = nrow(datos)))
  err <- sapply(1:k, function(g) {
    m <- lm(formula, data = datos[grupo != g, ])
    y <- datos[grupo == g, all.vars(formula)[1]]
    mean((y - predict(m, datos[grupo == g, ]))^2)
  })
  sqrt(mean(err))
}
sapply(list(examen = nota ~ admision, asis_labs = nota ~ asistencia + labs,
            tres = nota ~ admision + asistencia + labs, con_carrera = nota ~ asistencia + labs + carrera),
       cv_recm, datos = est)

cv_recm <- function(formula, datos, k = 10, semilla = 2026) { set.seed(semilla); grupo <- sample(rep(1:k, length.out = nrow(datos)))
  err <- sapply(1:k, function(g) { m <- lm(formula, data = datos[grupo != g, ]); y <- datos[grupo == g, all.vars(formula)[1]]; mean((y - predict(m, datos[grupo == g, ]))^2) }); sqrt(mean(err)) }
cvr <- sapply(list(examen = nota ~ admision, asis_labs = nota ~ asistencia + labs, tres = nota ~ admision + asistencia + labs, con_carrera = nota ~ asistencia + labs + carrera), cv_recm, datos = est)

logit <- glm(aprobado ~ asistencia + labs, family = binomial, data = est)
summary(logit)$coefficients
exp(cbind(OR = coef(logit), confint.default(logit)))     # odds ratio con IC de Wald

lg <- glm(aprobado ~ asistencia + labs, family = binomial, data = est)
or <- exp(coef(lg)); orci <- exp(confint.default(lg))
p_80_70 <- predict(lg, data.frame(asistencia = 80, labs = 70), type = "response")
p_90_70 <- predict(lg, data.frame(asistencia = 90, labs = 70), type = "response")

xa <- seq(40, 100, by = 1)
par_libro()
plot(NA, xlim = c(40, 100), ylim = c(0, 1), xlab = "Asistencia (%)", ylab = "Probabilidad de aprobar")
cols <- c(COL["rojo"], COL["oro"], COL["azul"])
for (k in 1:3) lines(xa, predict(lg, data.frame(asistencia = xa, labs = c(50, 70, 90)[k]), type = "response"), lwd = 2, col = cols[k])
legend("bottomright", c("Laboratorios 50", "Laboratorios 70", "Laboratorios 90"), col = cols, lwd = 2, bty = "n")

m_a <- glm(aprobado ~ asistencia, family = binomial, data = est)
m_b <- glm(aprobado ~ asistencia + labs, family = binomial, data = est)
anova(m_a, m_b, test = "Chisq")

lrt <- anova(glm(aprobado ~ asistencia, family = binomial, data = est), glm(aprobado ~ asistencia + labs, family = binomial, data = est), test = "Chisq")

lr <- glm(reprobo ~ anio_curso + cuatrimestre + desde2020, family = binomial, data = isr)
orr <- exp(coef(lr)); orrci <- exp(confint.default(lr)); clr <- coef(summary(lr))

set.seed(2026)
idx2 <- sample(n, 140); lgt <- glm(I(1 - aprobado) ~ asistencia + labs, family = binomial, data = est[idx2, ])
pp <- predict(lgt, est[-idx2, ], type = "response"); real <- 1 - est$aprobado[-idx2]
cm_tab <- function(u) { pred <- as.integer(pp >= u); c(VP = sum(pred == 1 & real == 1), FP = sum(pred == 1 & real == 0), FN = sum(pred == 0 & real == 1), VN = sum(pred == 0 & real == 0)) }
m50 <- cm_tab(0.5); m30 <- cm_tab(0.3)
met <- function(m) c(exact = (m["VP"] + m["VN"]) / sum(m), sens = m["VP"] / (m["VP"] + m["FN"]), esp = m["VN"] / (m["VN"] + m["FP"]))
k50 <- met(m50); k30 <- met(m30)

um <- sort(unique(c(0, pp, 1)), decreasing = TRUE)
roc <- t(sapply(um, function(u) { pred <- pp >= u; c(fpr = mean(pred[real == 0]), tpr = mean(pred[real == 1])) }))
par_libro(); par(pty = "s")
plot(roc[, "fpr"], roc[, "tpr"], type = "s", lwd = 2, col = COL["azul"], xlab = "1 − especificidad", ylab = "Sensibilidad", xlim = c(0, 1), ylim = c(0, 1))
abline(0, 1, lty = 2, col = COL["gris"])
points(1 - c(k50[3], k30[3]), c(k50[2], k30[2]), pch = 19, col = COL["rojo"], cex = 1.2)

auc <- mean(outer(pp[real == 1], pp[real == 0], ">") + 0.5 * outer(pp[real == 1], pp[real == 0], "=="))
