suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
options(encoding = "UTF-8", OutDec = ".", digits = 5)
suppressPackageStartupMessages({ library(knitr); library(datasets) })
knitr::opts_chunk$set(
  echo = TRUE, message = FALSE, warning = FALSE,
  comment = "#>", collapse = TRUE,
  fig.width = 6.5, fig.height = 4, dpi = 300,
  out.width = "90%", dev = "png", dev.args = list(type = "cairo")
)
# Paleta y estilo base de los gráficos del libro
COL <- c(azul = "#1F3864", oro = "#B58B2A", rojo = "#C0392B", verde = "#2E7D4F", gris = "#7F7F7F")
par_libro <- function() par(mar = c(4.2, 4.2, 2.2, 1), cex.axis = 0.9, las = 1, family = "sans")

# Formato de números en el texto: coma decimal
f  <- function(x, d = 2) formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = " ")
pc <- function(x, d = 1) paste0(f(100 * x, d), " %")
ic <- function(a, b, d = 2) paste0("(", f(a, d), "; ", f(b, d), ")")

# Resolvedor de rutas (capítulos incluidos como child)
.p <- function(x) {
  base <- if (file.exists(file.path(".", x))) "." else ".."
  normalizePath(file.path(base, x), mustWork = FALSE)
}
