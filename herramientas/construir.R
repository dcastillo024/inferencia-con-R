# Construye el sitio completo en docs/ y los scripts descargables en scripts/.
# Uso (desde la carpeta del repositorio):  Rscript herramientas/construir.R
# Requiere data/Record_Unificado_anonimo.csv (no se publica; está en Moodle).
stopifnot(file.exists("data/Record_Unificado_anonimo.csv"))
Sys.setlocale("LC_CTYPE", "C.UTF-8")

# 1. Scripts descargables a partir de las páginas de cada capítulo
dir.create("scripts", showWarnings = FALSE)
for (n in sprintf("%02d", 1:15)) {
  tmp <- tempfile(fileext = ".R")
  knitr::purl(paste0("cap", n, ".Rmd"), output = tmp, documentation = 0, quiet = TRUE)
  cod <- readLines(tmp, encoding = "UTF-8")
  cod <- cod[!grepl('^source\\("_setup.R"\\)|^knitr::opts_chunk|^if \\(!exists\\("\\.p"\\)\\)', cod)]
  cab <- c(paste0("# Capítulo ", as.integer(n), " · Inferencia estadística con R (IS-241, edición 2027)"),
           "# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,",
           "# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).",
           "", 'source("R/funciones.R")', "")
  writeLines(c(cab, cod), paste0("scripts/cap", n, ".R"), useBytes = TRUE)
}

# 2. Sitio
rmarkdown::render_site(quiet = TRUE)
file.create("docs/.nojekyll")
cat("Sitio construido en docs/\n")
