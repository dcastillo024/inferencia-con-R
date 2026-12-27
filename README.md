# Inferencia estadística con R

**Conocer en parte, decidir con evidencia** · Sitio de código del libro de texto del curso IS-241 Estadística Inferencial (edición 2027), de Dodanim Castillo A.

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
| `data/` | Carpeta vacía: aquí va el registro de notas, que **no** se publica |

## Datos y privacidad

El registro de notas anonimizado (`Record_Unificado_anonimo.csv`) no forma parte del repositorio: contiene notas reales, aunque no tenga identificadores. Los estudiantes lo descargan desde Moodle y lo guardan en `data/`. El archivo `.gitignore` impide subirlo por error. Ninguna tabla ni figura del sitio muestra grupos con menos de cinco casos.

El solucionario de los desafíos es material del docente y tampoco está en el repositorio.

## Cómo usar el código

1. Descargue el repositorio (botón **Code → Download ZIP**) o clónelo.
2. Abra la carpeta como proyecto en RStudio.
3. Copie el CSV del registro en `data/`.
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
