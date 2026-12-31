# Patología quirúrgica maxilar: código del artículo

Código y resultados agregados de "Day-case surgery and the epidemiology of impacted teeth and jaw lesions in Chile: a
nationwide study of hospital discharge and diagnosis-related group data, 2002-2025" (Sáenz-Ravello G,
Fisher EL; aceptado en Medicina Oral Patología Oral y Cirugía Bucal, diciembre de 2026).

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
| `R/revision.R` | Análisis de la revisión: completitud, pabellón DEIS, tendencia del panel, solo FONASA, sensibilidades del modelo mixto, serie hasta 2024 |
| `R/funciones.R` | Joinpoint binomial negativo con bootstrap, áreas pequeñas y MOR |
| `R/fonasa.R` | Construye `datos/poblacion_fonasa.csv.gz` desde los archivos de beneficiarios de FONASA (diciembre de cada año). Necesita las bases originales y no hace falta para reproducir el artículo |
| `validacion/` | Simulación de cobertura de los intervalos (150 series) |
| `resultados/` | Salidas agregadas. Las del prefijo `rev_` vienen de `revision.R` |

## Entradas

`inst/extdata/` (tablas publicadas), `data-casos/` (casos GRD clasificados, derivados de bases públicas anonimizadas),
`dictionaries/` y `datos/`. Los valores GRD están en pesos de octubre de 2025.

## Qué reproduce

- **Exacto:** conteos, tasas, tramos y años de quiebre, CPA y AAPC puntuales, razones de tasas 2020-2021, variación
  entre Servicios, modelo mixto y valor GRD. Los conteos y tasas del artículo también son controles de la plataforma
  (`dictionaries/controles_publicaciones.csv`, 11 de 11 coinciden).
- **IC por bootstrap de la Tabla 2:** la corrida con que se armó la tabla publicada (revisión del 23-12-2026) no quedó
  guardada. Este código produce otra realización del mismo método; los límites difieren en décimas, salvo dientes
  incluidos 2006-2012 y 2012-2016, donde cerca del 2% de las réplicas desplaza los quiebres y el percentil 2,5 cambia
  mucho entre corridas. La significancia de todos los tramos es la misma. Los valores publicados están en
  `resultados/tabla2_publicada.csv`, que es la referencia del artículo.
- Desde el 31-12-2026, cada corrida deja `resultados/PROCEDENCIA.json` (ver `articulos/README.md`).
