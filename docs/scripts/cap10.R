# Capítulo 10 · Inferencia estadística con R (IS-241, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]   # se descarta un registro con año inválido (2099)
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)
fin <- reg[reg$Ano >= 2015 & reg$Ano <= 2025 & reg$EstadoNota %in% c("Aprobado", "Reprobado", "Retirado") &
           reg$carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"), ]
isf <- reg[grepl("^IS", reg$Curso) & reg$Ano >= 2015 & reg$Ano <= 2025 & reg$EstadoNota %in% c("Aprobado", "Reprobado", "Retirado"), ]
isf$nivel <- paste0("Año ", substr(isf$Curso, 3, 3))
v_cramer <- function(tab) { x2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  as.numeric(sqrt(x2 / (sum(tab) * (min(dim(tab)) - 1)))) }

tabla_estado <- table(fin$EstadoNota)
tabla_estado
round(100 * prop.table(tabla_estado), 1)

tc <- table(Carrera = fin$carrera, Estado = fin$EstadoNota)
addmargins(tc)

round(100 * prop.table(tc, 1), 1)

pr <- prop.table(tc, 1)[, c("Aprobado", "Reprobado", "Retirado")]
par_libro(); par(mar = c(4.2, 4.2, 1, 7.5), xpd = TRUE)
barplot(t(100 * pr), col = c(COL["azul"], COL["rojo"], COL["oro"]), border = "white", ylim = c(70, 100), xpd = FALSE,
        ylab = "Porcentaje dentro de la carrera", xlab = "Carrera")
legend("topright", inset = c(-0.27, 0), c("Aprobado", "Reprobado", "Retirado"), fill = c(COL["azul"], COL["rojo"], COL["oro"]), bty = "n")

par_libro()
curve(dchisq(x, 2), 0, 25, lwd = 2, col = COL["gris"], ylab = "Densidad", xlab = expression(chi^2), ylim = c(0, 0.3))
curve(dchisq(x, 5), add = TRUE, lwd = 2, col = COL["azul"]); curve(dchisq(x, 10), add = TRUE, lwd = 2, col = COL["oro"])
segments(qchisq(0.95, 5), 0, qchisq(0.95, 5), dchisq(qchisq(0.95, 5), 5), col = COL["rojo"], lwd = 2)
legend("topright", c("2 gl", "5 gl", "10 gl"), col = c(COL["gris"], COL["azul"], COL["oro"]), lwd = 2, bty = "n")

set.seed(11)
dig <- sample(0:9, 500, replace = TRUE)
o101 <- table(factor(dig, levels = 0:9)); ct101 <- chisq.test(o101)

set.seed(11)
dig <- sample(0:9, 500, replace = TRUE)
chisq.test(table(factor(dig, levels = 0:9)))     # p = 0,1 para todos, por defecto

nn <- reg$Nota[!is.na(reg$Nota) & reg$Nota > 0 & reg$Ano >= 2015 & reg$Ano <= 2025]
nn <- nn[nn == round(nn)]
ud <- table(factor(nn %% 10, levels = 0:9)); ct102 <- chisq.test(ud)
n69 <- sum(nn == 69); n70 <- sum(nn == 70); n68 <- sum(nn == 68); n71 <- sum(nn == 71)

fr <- table(factor(nn[nn >= 60 & nn <= 80], levels = 60:80))
par_libro()
barplot(fr, col = ifelse(names(fr) %in% c("69", "70"), COL["rojo"], COL["azul"]), border = NA, xlab = "Nota", ylab = "Frecuencia")

m103 <- matrix(c(28, 12, 22, 18, 10, 30), nrow = 2, dimnames = list(Carrera = c("Sistemas", "Administración"), Lenguaje = c("Python", "R", "Java")))
m103 <- matrix(c(28, 12, 18, 22, 30, 10), nrow = 2, byrow = FALSE, dimnames = list(Carrera = c("Sistemas", "Administración"), Lenguaje = c("Python", "R", "Java")))
ct103 <- chisq.test(m103)

encuesta <- matrix(c(28, 12, 18, 22, 30, 10), nrow = 2,
                   dimnames = list(Carrera = c("Sistemas", "Administración"), Lenguaje = c("Python", "R", "Java")))
prueba <- chisq.test(encuesta)
prueba
prueba$expected

tn <- table(Nivel = isf$nivel, Estado = isf$EstadoNota); ct104 <- chisq.test(tn)

tn <- table(Nivel = isf$nivel, Estado = isf$EstadoNota)
tn
round(100 * prop.table(tn, 1), 1)
chisq.test(tn)

lep <- matrix(c(1, 0, 0, 9), nrow = 2, dimnames = list(Origen = c("Samaritano", "Otro"), Volvio = c("Sí", "No")))
fl <- fisher.test(lep)

fisher.test(matrix(c(1, 0, 0, 9), nrow = 2))$p.value

m106 <- matrix(c(7, 3, 2, 11), nrow = 2, dimnames = list(Taller = c("Sí", "No"), Aprobó = c("Sí", "No")))
m106 <- matrix(c(11, 4, 3, 9), nrow = 2, byrow = TRUE, dimnames = list(Taller = c("Asistió", "No asistió"), Resultado = c("Aprobó", "Reprobó")))
f106 <- fisher.test(m106); c106 <- suppressWarnings(chisq.test(m106))

prueba_nivel <- chisq.test(tn)
round(prueba_nivel$stdres, 2)

sr <- ct104$stdres

par_libro(); par(mar = c(4.2, 4.2, 1, 1))
bp <- barplot(t(sr), beside = TRUE, col = ifelse(t(sr) > 0, COL["azul"], COL["rojo"]), border = NA,
              ylab = "Residuo estandarizado", ylim = c(-8, 8), names.arg = rownames(sr))
text(bp, ifelse(t(sr) > 0, t(sr) + 0.6, t(sr) - 0.6), rep(c("A", "R", "Ret"), ncol(t(sr))), cex = 0.7)
abline(h = c(-2, 2), lty = 2); abline(h = 0)

v_nivel <- v_cramer(tn); v_carr <- v_cramer(tc); v_enc <- v_cramer(m103)

v_cramer <- function(tab) {
  x2 <- chisq.test(tab, correct = FALSE)$statistic
  as.numeric(sqrt(x2 / (sum(tab) * (min(dim(tab)) - 1))))
}
c(nivel_vs_estado = v_cramer(tn), carrera_vs_estado = v_cramer(tc), encuesta = v_cramer(encuesta))

t22 <- table(Ingenieria = ifelse(fin$carrera == "ING", "ING", "Otras"), Reprobo = fin$EstadoNota == "Reprobado")
t22 <- t22[c("ING", "Otras"), c("TRUE", "FALSE")]
or22 <- (t22[1, 1] * t22[2, 2]) / (t22[1, 2] * t22[2, 1])
se22 <- sqrt(sum(1 / t22)); ci22 <- exp(log(or22) + c(-1, 1) * 1.96 * se22)
p22 <- t22[, 1] / rowSums(t22)

total <- apply(UCBAdmissions, c(1, 2), sum)          # sumando los seis departamentos
round(prop.table(total, 2)["Admitted", ], 3)         # tasa de admisión por sexo
por_depto <- round(prop.table(UCBAdmissions, c(2, 3))["Admitted", , ], 2)
por_depto                                            # tasa por sexo dentro de cada departamento

tot <- apply(UCBAdmissions, c(1, 2), sum); ta <- prop.table(tot, 2)["Admitted", ]

isf$nivel_g <- ifelse(isf$nivel %in% c("Año 4", "Año 5"), "Años 4-5", isf$nivel)
tg <- table(isf$nivel_g, isf$EstadoNota)
tg
min(chisq.test(tg)$expected)       # el esperado mínimo sube

isf$nivel_g <- ifelse(isf$nivel %in% c("Año 4", "Año 5"), "Años 4-5", isf$nivel)
tg <- table(isf$nivel_g, isf$EstadoNota)

suprime <- function(tab, umbral = 5) {
  out <- tab
  out[tab > 0 & tab < umbral] <- NA          # se marcan como no publicables
  out
}
cursos <- table(isf$Curso[isf$Ano == 2025], isf$EstadoNota[isf$Ano == 2025])
cursos_pub <- suprime(cursos)
head(cursos_pub, 6)

cursos <- table(isf$Curso[isf$Ano == 2025], isf$EstadoNota[isf$Ano == 2025])
n_sup <- sum(cursos > 0 & cursos < 5)
