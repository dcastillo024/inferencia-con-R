# Inferencia estadística con R

**Conocer en parte, decidir con evidencia** · Sitio de código del libro *Inferencia estadística con R* (primera edición, 2027), de Dodanim Castillo Arauz.

Sitio publicado: <https://dcastillo024.github.io/inferencia-con-R/>

## Contenido

| Carpeta o archivo | Qué contiene |
| --- | --- |
| `capNN.Rmd` | Página de código de cada capítulo (1 a 15): bloques de R del libro, en orden, y el desafío de integración |
| `scripts/capNN.R` | El mismo código como script, listo para ejecutar en RStudio |
| `R/funciones.R` | Funciones auxiliares del libro (formato, tamaño de muestra, remuestreo, tamaños del efecto, regresión) |
| `index.Rmd`, `datos.Rmd`, `funciones.Rmd`, `instalar.Rmd`, `tablas.Rmd`, `formulario.Rmd`, `glosario.Rmd`, `guia-informes.Rmd`, `acerca.Rmd` | Demás páginas del sitio |
| `_site.yml`, `estilos.css`, `_footer.html`, `_setup.R` | Configuración y estilo del sitio |
| `herramientas/` | Scripts para regenerar el sitio |
| `docs/` | Sitio construido (lo que publica GitHub Pages) |
| `data/` | El registro simulado de notas (`registro_simulado.csv`) |

## Datos y privacidad

El registro de notas (`data/registro_simulado.csv`) es **simulado**: reproduce la estructura de un registro académico real, pero no contiene datos de personas reales. Aun así, el libro lo trata como si fuera real y ninguna tabla ni figura del sitio muestra grupos con menos de cinco casos.

## Cómo usar el código

1. Descargue el repositorio (botón **Code → Download ZIP**) o clónelo.
2. Abra la carpeta como proyecto en RStudio.
3. Compruebe que `data/registro_simulado.csv` está en la carpeta (viene incluido).
4. Abra el script del capítulo (`scripts/capNN.R`) y ejecútelo.

Todo el código usa solo R base.

## Cómo regenerar el sitio

Requisitos: R, los paquetes `rmarkdown` y `knitr`, y el CSV en `data/`.

```bash
# 1. Si cambió el libro, regenerar las páginas de los capítulos
python3 herramientas/generar_paginas.py RUTA/AL/LIBRO/partes
# 2. Construir los scripts y el sitio en docs/
Rscript herramientas/construir.R
```

Después, confirme y suba los cambios (`git add -A && git commit && git push`). GitHub Pages publica automáticamente la carpeta `docs/` de la rama `main`.

## Publicación en GitHub Pages

En el repositorio: **Settings → Pages → Build and deployment → Source: Deploy from a branch**, rama `main`, carpeta `/docs`.
