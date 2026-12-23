# Patología quirúrgica maxilar: código del artículo

Código y resultados agregados de "Day-case surgery and the epidemiology of impacted teeth and jaw lesions in Chile: a
nationwide study of hospital discharge and diagnosis-related group data, 2002-2025" (en revisión).

## Cómo correrlo

Desde la raíz del repositorio, con R 4.2 o posterior en UTF-8 y los paquetes `data.table`, `ggplot2`, `MASS`, `lme4`,
`sandwich`, `yaml`, `jsonlite` y `ragg`:

```
Rscript articulos/patologia_maxilar/R/analisis.R
Rscript articulos/patologia_maxilar/R/revision.R
```

El bootstrap de Joinpoint usa 1.999 réplicas y demora varios minutos. Para una prueba rápida: `CMF_BOOT=19`.

| Archivo | Contenido |
|---|---|
| `R/analisis.R` | Tablas 1 a 3, variación entre Servicios de Salud, panel de hospitales y modelo mixto |
| `R/revision.R` | Análisis de la revisión: completitud, pabellón DEIS, tendencia del panel, solo FONASA, sensibilidades ecológicas y del modelo mixto, serie hasta 2024 |
| `R/funciones.R` | Joinpoint binomial negativo con bootstrap, áreas pequeñas y MOR |
| `R/fonasa.R` | Construye `datos/poblacion_fonasa.csv.gz` desde los archivos de beneficiarios de FONASA (diciembre de cada año). Necesita las bases originales y no hace falta para reproducir el artículo |
| `validacion/` | Simulación de cobertura de los intervalos (150 series) |
| `resultados/` | Salidas agregadas. Las del prefijo `rev_` vienen de `revision.R` |

## Entradas

`inst/extdata/` (tablas publicadas), `data-casos/` (casos GRD clasificados, derivados de bases públicas anonimizadas),
`dictionaries/` y `datos/`. Los valores GRD están en pesos de octubre de 2025.
