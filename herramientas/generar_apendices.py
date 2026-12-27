#!/usr/bin/env python3
"""Genera las páginas de consulta del sitio a partir de los apéndices del libro.
Uso: python3 herramientas/generar_apendices.py RUTA/partes"""
import re, sys, pathlib
P = pathlib.Path(sys.argv[1]); S = pathlib.Path(__file__).resolve().parent.parent
PAG = {"apA": ("instalar", "R y RStudio para inferencia"), "apB": ("datos", "Datos del libro"),
       "apC": ("tablas", "Tablas estadísticas"), "apE": ("formulario", "Formulario"),
       "apF": ("glosario", "Glosario español-inglés"), "apG": ("guia-informes", "Guía de redacción de informes")}
AVISO = {"datos": """::: {.aviso}
**Descargar el registro.** El archivo [`registro_simulado.csv`](https://raw.githubusercontent.com/dcastillo024/inferencia-con-R/main/data/registro_simulado.csv) está en la carpeta `data/` del repositorio. Si descarga el repositorio completo, ya viene incluido; si solo quiere los datos, use el enlace (clic derecho → *Guardar enlace como*). Los datos son **simulados**: no corresponden a personas ni a notas reales.
:::
"""}
for ap, (pag, tit) in PAG.items():
    t = (P / f"{ap}.Rmd").read_text(encoding="utf-8")
    t = re.sub(r"^# Apéndice [A-G]\..*\n", "", t, count=1, flags=re.M)
    t = re.sub(r"^(#+ .*?) \{-\}$", r"\1", t, flags=re.M)
    cab = f'---\ntitle: "{tit}"\n---\n\n```{{r config-sitio, include=FALSE}}\nsource("_setup.R")\n```\n\n' + AVISO.get(pag, "")
    (S / f"{pag}.Rmd").write_text(cab + "\n" + t.lstrip("\n"), encoding="utf-8")
    print(pag)
