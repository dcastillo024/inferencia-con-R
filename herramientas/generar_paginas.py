#!/usr/bin/env python3
"""Genera las páginas de código del sitio (capNN.Rmd) a partir de los capítulos del libro.

Uso: python3 herramientas/generar_paginas.py RUTA/partes

De cada capítulo conserva los títulos de sección y todos los bloques de código R
(los visibles se muestran con su salida; los ocultos se ejecutan en silencio porque
los visibles dependen de ellos), y la sección «Desafío de integración en R» completa.
Se omite la prosa del libro, que está en el documento de Word.
"""
import re, sys, pathlib

PARTES = pathlib.Path(sys.argv[1])
SALIDA = pathlib.Path(__file__).resolve().parent.parent

OMITIR_ETIQUETAS = ("ejercicios-calc", "resp-cap")


def etiqueta(cabecera):
    m = re.match(r"```\{r\s*([^,}\s]*)", cabecera)
    return m.group(1) if m else ""


def procesar(n):
    src = (PARTES / f"cap{n:02d}.Rmd").read_text(encoding="utf-8").split("\n")
    titulo, items, en_desafio, desafio = None, [], False, []
    i = 0
    while i < len(src):
        l = src[i]
        if l.startswith("```{r"):
            j = i + 1
            while not src[j].startswith("```"):
                j += 1
            bloque = src[i:j + 1]
            et = etiqueta(l)
            if not et.startswith(OMITIR_ETIQUETAS):
                if et.endswith("-setup"):
                    bloque[0] = "```{r " + et + ", results='hide'}"
                    bloque = [b for b in bloque if not b.startswith('if (!exists(".p"))')]
                items.append(("chunk", bloque))
            i = j + 1
            continue
        if l.startswith("# Capítulo"):
            titulo = l[2:].strip()
        elif l.startswith("## Desafío de integración en R"):
            en_desafio = True
        elif en_desafio and l.startswith("## "):
            en_desafio = False
        if en_desafio:
            desafio.append(l)
        elif re.match(r"^#{2,3} ", l):
            items.append(("titulo", l))
        i += 1

    # quitar títulos que no tienen código debajo
    limpio = []
    for k, (tipo, cont) in enumerate(items):
        if tipo == "titulo":
            nivel = len(cont.split(" ")[0])
            tiene = False
            for t2, c2 in items[k + 1:]:
                if t2 == "chunk":
                    if "include=FALSE" not in c2[0] and "include = FALSE" not in c2[0]:
                        tiene = True
                        break
                    continue
                if len(c2.split(" ")[0]) <= nivel:
                    break
            if not tiene:
                continue
            limpio.append(cont)
        else:
            limpio.append("\n".join(cont))
    corto = titulo.split(". ", 1)[1]
    cab = f'''---
title: "{titulo}"
---

```{{r config-sitio, include=FALSE}}
source("_setup.R")
knitr::opts_chunk$set(dpi = 144, out.width = "100%")
```

::: {{.aviso}}
Esta página reúne el código R del **capítulo {n}** del libro, en el mismo orden del texto y con sus salidas reales.
La explicación de cada ejemplo está en el libro. Para trabajar en su computadora, descargue el script
[`cap{n:02d}.R`](scripts/cap{n:02d}.R) y lea antes la página [Datos](datos.html).
:::

'''
    cuerpo = "\n\n".join(limpio)
    if desafio:
        cuerpo += "\n\n" + "\n".join(desafio).strip() + "\n"
    (SALIDA / f"cap{n:02d}.Rmd").write_text(cab + cuerpo + "\n", encoding="utf-8")
    return corto


if __name__ == "__main__":
    for n in range(1, 16):
        print(n, procesar(n))
