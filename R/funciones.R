# =============================================================================
# Funciones auxiliares del libro
# «Inferencia estadística con R: conocer en parte, decidir con evidencia»
# IS-241 Estadística Inferencial · Edición 2027
#
# Uso:  source("R/funciones.R")
# Todas usan solo R base.
# =============================================================================

# --- Estilo de los gráficos del libro ----------------------------------------
COL <- c(azul = "#1F3864", oro = "#B58B2A", rojo = "#C0392B", verde = "#2E7D4F", gris = "#7F7F7F")
par_libro <- function() par(mar = c(4.2, 4.2, 2.2, 1), cex.axis = 0.9, las = 1, family = "sans")
.p <- function(x) normalizePath(x, mustWork = FALSE)    # rutas relativas a la carpeta del proyecto

# --- Formato de números con coma decimal (para informes en español) ----------
f  <- function(x, d = 2) formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = " ")
pc <- function(x, d = 1) paste0(f(100 * x, d), " %")                  # porcentaje
ic <- function(a, b, d = 2) paste0("(", f(a, d), "; ", f(b, d), ")")   # intervalo
fpv <- function(p) ifelse(p < 0.0001, "menor que 0,0001", f(p, 4))      # valor p

# --- Lectura y limpieza del registro anonimizado (capítulos 1 a 15) ----------
leer_registro <- function(ruta = "data/Record_Unificado_anonimo.csv") {
  reg <- read.csv(ruta, encoding = "UTF-8")
  reg$Curso <- toupper(reg$Curso)                         # normaliza códigos de curso
  reg <- reg[!is.na(reg$Ano) & reg$Ano <= 2026, ]         # descarta un año inválido (2099)
  reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)   # TEOL01 -> TEO
  reg
}

# Suprime las celdas con menos de 'umbral' casos antes de publicar una tabla (cap. 10)
suprime <- function(tab, umbral = 5) { out <- tab; out[tab > 0 & tab < umbral] <- NA; out }

# --- Intervalos y cobertura (capítulo 5) -------------------------------------
ic_wilson <- function(x, n, conf = 0.95) prop.test(x, n, conf.level = conf, correct = FALSE)$conf.int

cobertura_sim <- function(p, n, metodo = c("wald", "wilson"), B = 5000) {
  metodo <- match.arg(metodo); x <- rbinom(B, n, p); ph <- x / n; z <- qnorm(0.975)
  if (metodo == "wald") { e <- z * sqrt(ph * (1 - ph) / n); li <- ph - e; ls <- ph + e }
  else { c0 <- (ph + z^2 / (2 * n)) / (1 + z^2 / n)
         e <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / (1 + z^2 / n); li <- c0 - e; ls <- c0 + e }
  mean(li <= p & p <= ls)
}

# --- Tamaño de muestra (capítulo 6) ------------------------------------------
n_media <- function(E, sigma, conf = 0.95, N = Inf, respuesta = 1) {
  z <- qnorm(1 - (1 - conf) / 2); n0 <- (z * sigma / E)^2
  n <- if (is.finite(N)) n0 / (1 + (n0 - 1) / N) else n0
  ceiling(n / respuesta)
}
n_proporcion <- function(E, p = 0.5, conf = 0.95, N = Inf, respuesta = 1) {
  z <- qnorm(1 - (1 - conf) / 2); n0 <- z^2 * p * (1 - p) / E^2
  n <- if (is.finite(N)) n0 / (1 + (n0 - 1) / N) else n0
  ceiling(n / respuesta)
}

# --- Informe automático de una prueba t (capítulo 8) -------------------------
informe_media <- function(x, mu0, alternativa = "two.sided", etiqueta = "la media", unidad = "") {
  x <- x[!is.na(x)]; tt <- t.test(x, mu = mu0, alternative = alternativa)
  rel <- c(two.sided = "es distinta de", greater = "es mayor que", less = "es menor que")[alternativa]
  ev <- if (tt$p.value < 0.05) "Hay evidencia de que" else "No hay evidencia suficiente de que"
  li <- if (is.finite(tt$conf.int[1])) f(tt$conf.int[1], 1) else "-∞"
  ls <- if (is.finite(tt$conf.int[2])) f(tt$conf.int[2], 1) else "∞"
  paste0(ev, " ", etiqueta, " ", rel, " ", f(mu0, 1), unidad, ". Estimación: ", f(mean(x), 1), unidad,
         " (n = ", length(x), "); IC 95 %: [", li, "; ", ls, "]; t = ", f(tt$statistic, 2),
         ", gl = ", tt$parameter, ", valor p = ", fpv(tt$p.value), ".")
}

# --- Tamaño del efecto (capítulos 9 a 11) ------------------------------------
d_cohen <- function(x, y) {
  nx <- length(x); ny <- length(y)
  sp <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2)); (mean(x) - mean(y)) / sp
}
v_cramer <- function(tab) {
  x2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  as.numeric(sqrt(x2 / (sum(tab) * (min(dim(tab)) - 1))))
}
eta2 <- function(modelo) { s <- summary(modelo)[[1]]; s[1, "Sum Sq"] / sum(s[, "Sum Sq"]) }

# --- Remuestreo (capítulo 12) ------------------------------------------------
perm_test <- function(x, y, estad = function(a, b) mean(a) - mean(b), B = 10000) {
  obs <- estad(x, y); z <- c(x, y); n1 <- length(x)
  sim <- replicate(B, { i <- sample(length(z), n1); estad(z[i], z[-i]) })
  list(observado = obs, valor_p = mean(abs(sim) >= abs(obs)), sim = sim)
}
boot_ic <- function(x, y = NULL, estad = function(a, b) mean(a) - mean(b), B = 10000, conf = 0.95) {
  b <- if (is.null(y)) replicate(B, estad(sample(x, replace = TRUE)))
       else replicate(B, estad(sample(x, replace = TRUE), sample(y, replace = TRUE)))
  quantile(b, c((1 - conf) / 2, 1 - (1 - conf) / 2))
}

# --- Regresión (capítulos 13 y 14) -------------------------------------------
vif_manual <- function(datos) sapply(names(datos), function(v)
  1 / (1 - summary(lm(datos[[v]] ~ ., data = datos[setdiff(names(datos), v)]))$r.squared))

cv_recm <- function(formula, datos, k = 10, semilla = 2026) {
  set.seed(semilla); grupo <- sample(rep(1:k, length.out = nrow(datos)))
  err <- sapply(1:k, function(g) {
    m <- lm(formula, data = datos[grupo != g, ]); y <- datos[grupo == g, all.vars(formula)[1]]
    mean((y - predict(m, datos[grupo == g, ]))^2) })
  sqrt(mean(err))
}
auc <- function(p, real) mean(outer(p[real == 1], p[real == 0], ">") + 0.5 * outer(p[real == 1], p[real == 0], "=="))
matriz_confusion <- function(p, real, umbral = 0.5) {
  pred <- as.integer(p >= umbral)
  m <- c(VP = sum(pred == 1 & real == 1), FP = sum(pred == 1 & real == 0), FN = sum(pred == 0 & real == 1), VN = sum(pred == 0 & real == 0))
  c(m, exactitud = unname((m["VP"] + m["VN"]) / sum(m)), sensibilidad = unname(m["VP"] / (m["VP"] + m["FN"])),
    especificidad = unname(m["VN"] / (m["VN"] + m["FP"])))
}
