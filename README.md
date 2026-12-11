# Una cosecha para tu soledad: términos de intercambio y tipo de cambio real en Argentina

Código y datos para replicar el proyecto final de Macroeconomía III (Maestría en Economía, Universidad del CEMA, diciembre de 2026).

**Pregunta.** ¿Las mejoras persistentes de los términos del intercambio aprecian el tipo de cambio real argentino más que las transitorias?

**Paper.** [`paper/paper.pdf`](paper/paper.pdf). La derivación del modelo de transables y no transables está en el Apéndice A.

## Estructura

| Carpeta | Contenido |
|---|---|
| `R/` | Scripts de descarga, estimación y tablas |
| `data/` | Series descargadas el 30/11/2026, usadas en el paper |
| `output/` | Figuras, tablas en LaTeX y resultados de los tests |
| `paper/` | Fuente LaTeX, bibliografía y PDF |
| `substack/` | Las dos figuras del post de Substack |

## Replicación

Requiere R (≥ 4.0) con los paquetes `sandwich`, `lmtest`, `ggplot2` y `dplyr`, y una distribución de LaTeX con `pdflatex` y `bibtex`. Desde la raíz del repositorio:

```
Rscript R/02_baseline.R   # componentes, regresiones principales y figuras 1 y 2
Rscript R/03_robustez.R   # HP unilateral, raíz unitaria, cointegración y tablas LaTeX
Rscript R/04_figuras_substack.R  # las dos figuras del post de Substack
cd paper
pdflatex paper && bibtex paper && pdflatex paper && pdflatex paper
```

Los datos del paper ya están en `data/`. El script `R/01_datos.R` los vuelve a descargar de la API de Series de Tiempo de Argentina. Como el INDEC y el BCRA revisan sus series, una descarga nueva puede dar resultados levemente distintos de los del paper.

## Datos

| Serie | Fuente | Identificador en datos.gob.ar | Frecuencia |
|---|---|---|---|
| Índice de términos del intercambio (base 2004 = 100) | INDEC | `82.2_ITI_2004_T_27` | Trimestral, desde 1990 |
| Índice de Tipo de Cambio Real Multilateral (base 17/12/2015 = 100) | BCRA | `116.4_TCRZE_2015_D_36_4` | Diaria, promediada por trimestre en la API, desde 1997 |

API: <https://apis.datos.gob.ar/series/>. La fecha de descarga está en `data/fecha_descarga.txt`.
