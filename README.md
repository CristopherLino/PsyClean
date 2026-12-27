# PsyClean

Limpia los datos de tu investigación en psicología, paso a paso. Sube las respuestas de un Google Forms y obtén una base lista para analizar, sin escribir código.

**Abrir la app:** https://cristopherlino17-psyclean.share.connect.posit.cloud/

## Qué hace

- **Participantes:** corrige edades, unifica respuestas abiertas y aplica criterios de exclusión.
- **Escalas:** convierte las respuestas en números, invierte ítems y calcula puntajes por dimensión.
- **Calidad:** identifica respuestas invariables y casos atípicos.
- **Registro:** cada decisión queda documentada.

Al terminar se descargan la base limpia, el libro de códigos, la lista de casos excluidos, la tabla de participantes en formato APA 7 y un script de R que repite todo el proceso.

## Datos personales

Si usas PsyClean desde un enlace, tu archivo se procesa en un servidor en internet. Quita antes nombres, correos, documentos de identidad y teléfonos, o abre la app en tu computadora. El formulario de ejemplo incluido es ficticio.

## Abrir en tu computadora

```r
install.packages(c("shiny", "bslib", "DT", "readxl", "openxlsx", "stringi", "stringdist",
                   "jsonlite", "zip", "flextable", "officer", "ThesiStats"))
shiny::runGitHub("PsyClean", "CristopherLino", ref = "main")
```

## Cómo citar

Lino-Cruz, C. J. (2026). *PsyClean* (Versión 3.0) [Aplicación Shiny]. https://cristopherlino17-psyclean.share.connect.posit.cloud/

Desarrollado por Mg. Cristopher Junior Lino-Cruz
