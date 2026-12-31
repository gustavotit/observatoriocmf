# observatoriocmf (desarrollo, para 1.2.0)

- GRD: opción para excluir hospitales con registro atípico (parámetro `hospitales_atipicos`; hoy el 126100 de
  Magallanes), dimensión `hosp_atipico` del cubo y `cmf_query(excluir_atipicos = TRUE)`; aviso en el territorio por
  Servicio de Salud.
- GRD: numerador restringido a beneficiarios FONASA cuando el denominador es FONASA.
- DEIS: sensibilidad con el numerador restringido a egresos con pabellón (`solo_pabellon = TRUE`); los años sin el
  campo (2012, 2021-2025) quedan fuera y se avisan.
- Datos y métodos: regla de la tasa ajustada a la población chilena (años con más de 5% sin tramo de edad), datos
  faltantes por variable y fuente, y supresión también en tablas nacionales.
- Controles de patología maxilar (artículo aceptado en Med Oral): 57 de 58 coinciden.
- `articulos/`: regla de envío, `PROCEDENCIA.json` por corrida y código del artículo de la plataforma (Diseases).

# observatoriocmf 1.1.0 (2026-12-24)

- Tasas GRD por beneficiarios FONASA, panel fijo de hospitales y módulo de lista de espera separado de dotación

# observatoriocmf 1.0.1 (2026-12-24)

- Código del artículo de patología maxilar y corrección del pabellón GRD 2025

# observatoriocmf 1.0.0 (2026-11-26)

- Versión inicial pública del Observatorio de Cirugía Maxilofacial de Chile

# observatoriocmf (desarrollo)

## Denominador FONASA, panel fijo y lista de espera

- GRD: tasas por beneficiarios FONASA y panel fijo de hospitales, como opciones. Lo predeterminado y las cifras publicadas no cambian.
- Módulo nuevo de lista de espera, separado de dotación: consultas nuevas por mes desde junio de 2023 y cirugías por prestación
  (83 códigos: no se cuentan las biopsias de piel de Dermatología, 16-02-201).
- Pestaña "En espera" en patología maxilar, anomalías dentofaciales, fisuras y ATM.
- Funciones nuevas: `cmf_espera_consultas()`, `cmf_espera_cirugias()`, `cmf_plot_espera()`.

## Patología quirúrgica maxilar: código del artículo y correcciones

- Nuevo directorio `articulos/patologia_maxilar/`: código del artículo (`analisis.R`), análisis de la revisión (`revision.R`),
  funciones, beneficiarios FONASA por comuna y resultados agregados. Corre desde la raíz del repositorio.
- Corrección: **pabellón GRD 2025** salía 0% en todos los módulos. Ese año `USOSPABELLON` trae el tipo de pabellón en texto,
  y el ajuste hecho para 2020 lo leía como "sin pabellón". Si ningún valor se reconoce, ahora manda `FECHAINTERV1`.
  Corregidos `data-casos/casos_grd_2025.csv.gz` y el cubo publicado; ninguna otra columna cambia.
- Corrección: los efectos por hospital del modelo mixto (`mor_cma()`) se extraen antes del perfil de verosimilitud, que los
  encogía. El MOR, la varianza y los OR no cambian.

## Anomalías dentofaciales y cirugía ortognática

- Módulo **anomalías dentofaciales y cirugía ortognática** (`parches/anomalias_dentofaciales/`, disponible): cuatro
  subgrupos por diagnóstico K07. DEIS: hospitalización con K07 principal (sin procedimientos), público y privado. GRD:
  hospitalización + CMA con osteotomía ortognática (76.61-76.69); los K07 sin ella quedan como sensibilidad. Fisura y apnea
  del sueño con osteotomía, solo GRD. Indicador de osteotomía y valor GRD.
- Nuevo ajuste de módulo `subgrupo_sin_proc` (por fuente): los casos sin procedimiento del módulo pasan a un subgrupo propio,
  fuera de la definición principal.
- Corrección: **pabellón GRD 2020** salía 0% en todos los módulos. `USOSPABELLON` viene informado solo en algunos
  hospitales ese año y el respaldo con `FECHAINTERV1` solo se activaba si el año venía vacío entero. Ahora se aplica fila
  por fila cuando menos de la mitad lo informa. Requiere reclasificar el GRD 2020 (parche de cada módulo o actualización anual).
- Corrección: la tabla de pérdida de datos (*Métodos*) contaba los archivos de defunciones (2) como años. Ahora cuenta
  los años distintos usados (25). En el panel, la tabla de fuentes separa archivos y años publicados.

## Cáncer oral y orofaríngeo y mortalidad DEIS

- Nueva fuente **defunciones DEIS** (`defunciones_deis`, causa básica DIAG1): mapa de columnas del archivo
  `DEFUNCIONES_FUENTE_DEIS_1990_{año}_CIFRAS_OFICIALES.csv`, edad según `EDAD_TIPO`, tasas crudas y ajustadas por edad
  (OMS, Fay-Feuer) y por región y Servicio de Salud de residencia. Se registra con `"defunciones"` en
  `config_local.json` (notebooks de actualización anual y de parche): el archivo oficial y el preliminar semanal.
  Cada año se toma de un solo archivo (el oficial primero), se omite el año en curso incompleto y los años del
  archivo preliminar quedan marcados en el manifiesto, en el párrafo de métodos y en la app. `EDAD_TIPO` 0 = edad
  ignorada.
- Módulo **cáncer oral y orofaríngeo** (`parches/cancer_oral/`, en construcción hasta revisar los controles con el
  archivo real): 13 subgrupos por sitio CIE-10; base de lengua, amígdala lingual, paladar blando y úvula pasan a
  orofaringe; glándulas salivales (GBD C00-C08), resto de la faringe (C00-C14) y huesos maxilofaciales como
  sensibilidad. Tres fuentes: defunciones DEIS, egresos DEIS y GRD (hospitalización + CMA) con indicador de cirugía
  oncológica (resección, disección cervical o reconstrucción, CIE-9-MC).
- Controles: Ramírez et al. 2015 (defunciones DEIS 2002-2010, conteos por sitio y tasas por sexo) y Ortega
  Ceavichay et al. 2023 (tasas crudas 2014 y 2021). `controles_publicaciones.csv` acepta una columna final `sexo` (opcional) y varios
  subgrupos separados por `;`.
- Correcciones: `cmf_query(agrupacion = ...)` sin `by = "agrupacion"` devolvía el total del módulo (afectaba a
  "Tejidos duros" y "Lesiones de los maxilares" en la pregunta al observatorio); las tasas poblacionales de un
  período ya no suman en el numerador los años sin población INE (2001).
- La actualización anual conserva los casos de las fuentes que no se procesan en esa corrida (p. ej. defunciones
  sin archivo registrado) en vez de borrarlos.

## Valor GRD en pesos de octubre de 2025

- El valor GRD de todos los módulos se expresa en pesos de octubre de 2025 (estructura de precios 2024 × factor IPC
  1,0502), la misma moneda del estudio de carga económica del trauma facial. Nuevo parámetro
  `costos$referencia_precios` (año-mes), editable desde el panel; reemplaza a `anio_base_ipc`.
- Los conteos, las tasas y los controles contra las publicaciones no cambian (25 de 25 coinciden).
- Pregunta al observatorio: buscador con autocompletado en la portada (`cmf_preguntar()`).

## Consolidación: epidemiología y economía por ámbito

- Índice de la portada: cada ámbito tiene rectángulos de su color, sin relleno, que abren el explorador directo en
  **Epidemiología** o **Economía**; la fila completa sigue abriendo el explorador del módulo.
- Explorador con dos dimensiones. Economía (solo GRD): valor GRD total, medio por egreso y por 100.000 habitantes,
  días cama y estada media, con tendencia, territorio, composición del valor, tabla, cita, métodos y código
  (`cmf_query_eco()`); cifras al margen con el porcentaje del valor en CMA cuando el módulo la incluye. Epidemiología
  ya no muestra el valor GRD.
- Estudios económicos importados (`config/estudios_economicos.yml`, `pipeline/importar_estudio.R`): carga económica
  del trauma facial GRD 2019-2025 (notebook v2.20), con estimandos CEM, escenarios de productividad con IC 95%,
  serie anual y mapa por Servicio de Salud. Pestaña "Estudio" en Economía.
- Parches simples por módulo: `parches/<modulo>/` + `notebooks/parche_modulo.ipynb` (definición, diccionarios y
  controles de un módulo, reclasificación en minutos, zip del panel y carpeta para GitHub).
- `pipeline/cmf_local.py`: utilidades de los notebooks y `carpeta_github()` (carpeta limpia para subir a GitHub,
  sin bases crudas, caché, rutas locales ni respaldos; `data-casos` opcional).
- Patología quirúrgica maxilar pasa a **disponible** (25 de 25 controles coinciden tras el parche del 14-11-2026).
- El período del explorador se ajusta a los años de la fuente (GRD desde 2019).
- **Biblioteca** (antes "Artículos"): epidemiología CMF de Chile con tres tipos de referencia (reproducidas por el
  observatorio, series hospitalarias, estudios nacionales o regionales), filtros por ámbito, tipo, región y texto,
  y descarga RIS/CSV (`cmf_biblioteca()`, `cmf_biblioteca_ris()`). El panel tiene una pestaña Biblioteca para
  agregar referencias con autocompletado por DOI (Crossref) y quitarlas, sin tocar el YAML.
- **Fisuras con GRD 2019-2025** (sin publicar): 0-4 años, porque el GRD 2025 solo trae tramos quinquenales; tasa
  por 100.000 habitantes de 0-4 años y dimensión Economía. El rango de edad de un módulo puede ser por fuente.
- Portada más sobria (título corto, un párrafo, cifras junto a la lámina); números del índice en el color del ámbito.

- Módulo **Patología quirúrgica maxilar** (en construcción): definición revisada con GRD 2022-2023 reales. El
  análisis del artículo vive en un kit aparte que lee las salidas del observatorio.
- `pipeline/parche_modulo.R`: reclasifica un solo módulo en data-casos/ (filtra por código antes de armonizar)
  y corre la fase 2, sin la actualización anual completa. `CMF_SOLO_FASE2=1` fuerza la fase 2 en run_pipeline.R.
- Nueva dimensión `actividad` (Hospitalización | CMA) en casos, cubo, totales y `cmf_query(actividad = ...)`;
  selector en la app para los módulos que suman CMA. `actividades` por módulo en `modules.yml`; los demás
  módulos siguen siendo solo hospitalización (trauma e infecciones dan las mismas cifras).
- `excluir_si_proc` en el diccionario CIE-10 (p. ej. D16.4 con cirugía craneal). Columna `grupo` en
  `cie9mc_procedimientos.csv` para describir procedimientos.
- Compatibilidad: casos, cubos y totales clasificados antes de esta versión se leen como hospitalización.
  **Requiere rehacer la fase 1** para que el GRD incluya la CMA y el módulo use los subgrupos nuevos.

- Interfaz rediseñada a partir de "Continuum" y "1,374 Days" (Pentagram): titulares sans (Hanken Grotesk) sobre
  texto serif (Source Serif 4), también en rótulos y códigos CIE; firma ocre, esquinas rectas. Cada módulo tiene su
  color JAMA y una pestaña semicircular. Portada con la lámina de Gautier d'Agoty (1745-1746, Wellcome Collection),
  cifras e índice de módulos con enlaces que abren el explorador; cifras del período al margen. Sin rayas ni puntos
  medios en los textos.
- Pestaña "Artículos" con las publicaciones que el observatorio reproduce (config/publicaciones.yml), editable
  desde el panel de administración sin recalcular datos.
- Figuras estilo JAMA: tendencia con línea, IC 95% y tendencia lineal (segmentada con quiebre); barras con IC;
  mapa coroplético por región o Servicio de Salud (recuadro completo de la Región Metropolitana, SS 9-14); "sin dato" al final en gris.
  Pie de figura breve.
- Tablas de publicación (encabezados en castellano, tasa con IC en una columna, solo reglas horizontales); el
  diccionario muestra solo código, descripción, subgrupo y definición.
- Las vistas ya no muestran NA; el párrafo de métodos y la página de Métodos resumen la pérdida de datos.

- Primera corrida real completa: 22 de 25 controles coinciden. Craneosinostosis GRD: Q75.0 secundario con cirugía
  solo cuenta con DX1 craneofacial (Q67/Q75/Q87), como `SECONDARY_DX1_ALLOWED` del notebook v35.
- La caché de cada fuente usa la configuración de módulos resuelta para esa fuente: un cambio solo del GRD ya no
  reprocesa el DEIS.

- Tildes y Ñ: quitado de tildes explícito (no depende del iconv de Windows), reparación de mojibake ("PeÃ±alolÃ©n"),
  recuperación de comunas con carácter dañado ("NU\uFFFDOA") cuando calzan con un solo nombre, y detección de
  codificación en tres tramos del archivo.
- Calidad de datos: pestaña en la app con filas leídas, codificación, % sin región/edad/sexo/estada/condición,
  columnas ausentes y textos reparados o dañados por base y año; cada vista avisa cuántos egresos sin el dato no
  aparecen. Las exclusiones de los artículos se mantienen.
- La caché de cada base considera tamaño y fecha del archivo: si se reemplaza, se vuelve a procesar.

- Primera corrida real: GRD 2022 se cortaba en la línea 120.127 (una fila con un separador de más); ahora se lee
  completo (`fill = Inf`, requiere data.table >= 1.15). GRD 2025 ya no trae COMUNA: región y Servicio de Salud
  desde PROVINCIA (`dictionaries/provincias.csv`, de chilemapas). Productividad con las columnas de los artículos
  (`ingreso_diario_medio`, respaldo nacional por tramo). Lectura de `.csv.gz` sin R.utils.

- Pipeline en dos fases: la clasificación (DEIS/GRD, local y anual) guarda `data-casos/`; el cálculo (valor GRD,
  IPC, productividad, población, nacidos vivos, tasas y controles) corre también en GitHub Actions, así los
  parámetros se actualizan desde el panel y se recalculan sin las bases pesadas. Verificado: la fase 2 sobre
  `data-casos/` reproduce exactamente el cubo de la corrida completa.
- Población INE, productividad y nacidos vivos: si dos versiones cubren el mismo año, manda la más reciente.
- El notebook anual registra en el repositorio los parámetros de los artículos (una vez) y deja el repositorio
  listo para la primera publicación.

- Parámetros anuales (IPC, productividad): los años de egresos sin parámetro usan el último disponible (el de los
  artículos) y queda registrado en el log; la productividad se deflacta con el IPC de su propio año.
- Windows: la corrida local ya no fuerza `LANG=C.UTF-8` (Windows no lo reconoce y R leía mal los acentos); exige
  R >= 4.2 en UTF-8 y falla con mensaje claro si la corrida no genera datos nuevos.

- Flujo anual local: `notebooks/actualizacion_anual.ipynb` + `pipeline/actualizar_local.R` generan un zip de
  agregados que el panel sube en un solo commit; GitHub Actions solo despliega y versiona por defecto, y el
  pipeline se niega a reemplazar datos publicados si no hay bases accesibles.
- Cita con un único DOI (concepto de Zenodo) y, cuando exista, el artículo de referencia.
- El manifiesto ya no publica rutas locales (solo el nombre del archivo).

- Craneosinostosis GRD con la definición "principal" del notebook v35 (Q75.0/Q75.1 principal, Q87.0 con cirugía
  craneal y Q75.0 secundario con cirugía craneal); Q75.0 principal cuadra exacto 2019-2024.
- Nacidos vivos incluidos: DEIS por región 2001-2023 e INE provisional nacional 2024-2025 (los años solo
  nacionales calibran todas las regiones con el factor nacional).
- Controles GRD de trauma y craneosinostosis agregados (21 + 7 cifras).

- Controles automáticos contra las publicaciones (`controles_publicaciones.csv` → `controles.json`, en la app).
- Capacidad instalada y lista de espera (antes "Oferta y acceso") cargado con la Tabla S1 del manuscrito de dotación (29 Servicios, corte 30-09-2026).
- Infecciones DEIS: tasa ajustada a la población chilena 2002-2025 en 3 grupos (`ajustada_chile`); estadas
  > 365 días sin dato para la estada. Servicios de Salud con nombres vigentes (Tarapacá, Arica y Parinacota, Los Ríos).

- Trauma e infecciones: tasas por egresos y por habitantes en ambas fuentes. Craneosinostosis DEIS por 10.000
  nacidos vivos (cuadra exacto con la serie 2002-2025). Fisuras cuadran con la tabla 1 (8.238 egresos, 2002-2025).
- RISS de trauma GRD con ICDPIC-R 1.0.1 (réplica del notebook, validada contra icdpicr): bandas, trauma mayor
  (RISS >= 16) y RISS excluyendo las lesiones del módulo; tabla `severidad` con medianas.
- GRD 2022-2023 en UTF-16 y GRD 2024 en Latin-1; GRD 2025 con TRAMO_EDAD quinquenal (permite tasa ajustada).
- Previsión GRD en texto ("FONASA INSTITUCIONAL - (MAI) B"…) por coincidencia parcial; SISA con FF.AA. y de Orden.

- Métodos alineados con las publicaciones: definición DEIS de trauma con S02.0 y tasa por 1.000 egresos por trauma
  (CMTR 2026), mecanismo DEIS en 6 grupos desde DIAG2, grupos etarios de cada artículo por límite inferior del tramo,
  sin estandarización OMS en el DEIS, estada de 5 días o más, agrupaciones (tejidos duros/blandos) y tasa por
  egresos totales (sensibilidad de infecciones).
- Recodificación con los valores reales del DEIS (previsión 1-5/96/99, pertenencia en plural, sexo 3/9, etiquetas de
  edad neonatales y dañadas de 2025) y año del archivo en GRD.

# observatoriocmf 0.1.0

- Primera versión: pipeline de datos DEIS/GRD, diccionarios con descripciones, app pública y panel de administración.
