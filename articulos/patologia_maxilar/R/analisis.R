#!/usr/bin/env Rscript
# Patología quirúrgica maxilar en Chile ------------------------------------------------------------
# Egresos DEIS 2002-2025 (hospitalización, todos los prestadores) y GRD 2019-2025 (hospitalización + CMA,
# red pública). Todas las cifras poblacionales salen de cmf_query(), igual que la app del observatorio;
# solo la tabla de procedimientos (sección 6) usa los casos clasificados de data-casos/.
#
# Uso, desde la raíz del repositorio:  Rscript articulos/patologia_maxilar/R/analisis.R
# Entradas: inst/extdata/ (tablas publicadas), data-casos/ (casos GRD clasificados), R/ (código del paquete) y
# articulos/patologia_maxilar/datos/ (beneficiarios FONASA, generados con fonasa.R). Salidas: resultados/.

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
if (!isTRUE(l10n_info()[["UTF-8"]])) stop("R no está en UTF-8: en Windows usa R >= 4.2", call. = FALSE)
RAIZ <- normalizePath(".")
KIT <- file.path(RAIZ, "articulos", "patologia_maxilar")
DATOS <- file.path(KIT, "datos")
DIR_OBS <- file.path(RAIZ, "inst", "extdata")
if (!length(list.files(DIR_OBS, "^cubo\\."))) stop("Corre el script desde la raíz del repositorio observatoriocmf")
for (f in list.files(file.path(RAIZ, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
# Funciones internas del paquete que también usa el artículo.
interno <- function(f) if (exists(f, mode = "function")) get(f, mode = "function") else utils::getFromNamespace(f, "observatoriocmf")
cmf_pal <- interno("cmf_pal"); cmf_fuente <- interno("cmf_fuente"); mod_get <- interno("mod_get")
options(cmf.data_dir = DIR_OBS)
source(file.path(KIT, "R", "funciones.R"), encoding = "UTF-8")

# Denominadores: cada fuente con la población que cubre --------------------------------------------------------
# DEIS (todos los prestadores) -> población INE. GRD (red pública) -> beneficiarios FONASA (datos/poblacion_fonasa.csv.gz,
# de R/fonasa.R). Las consultas de GRD que usan población leen una copia de las tablas del observatorio donde
# poblacion.csv.gz es la de FONASA, con el mismo código de tasas, estandarización e IC. INE para GRD = sensibilidad.
DIR_INE <- DIR_OBS
DIR_FON <- NULL
if (file.exists(file.path(DATOS, "poblacion_fonasa.csv.gz"))) {
  DIR_FON <- file.path(tempdir(), "observatorio_fonasa")
  dir.create(DIR_FON, showWarnings = FALSE)
  for (f in list.files(DIR_INE, full.names = TRUE)) if (!grepl("^poblacion\\.", basename(f))) file.copy(f, DIR_FON, overwrite = TRUE)
  file.copy(file.path(DATOS, "poblacion_fonasa.csv.gz"), file.path(DIR_FON, "poblacion.csv.gz"), overwrite = TRUE)
}
POB_GRD <- if (is.null(DIR_FON)) "INE" else "FONASA"
GEO_FON <- if (file.exists(file.path(DATOS, "poblacion_fonasa_reporte.csv"))) fread(file.path(DATOS, "poblacion_fonasa_reporte.csv")) else NULL
con_pob <- function(pob, expr) {
  old <- options(cmf.data_dir = if (identical(pob, "FONASA") && !is.null(DIR_FON)) DIR_FON else DIR_INE)
  on.exit(options(old))
  expr
}
HOSP_ATIPICO <- Sys.getenv("CMF_HOSP_ATIPICO", "126100")   # Magallanes: 25,7% de los egresos GRD nacionales en 2024
B_BOOT <- as.integer(Sys.getenv("CMF_BOOT", "1999"))   # réplicas bootstrap de Joinpoint (0 = IC del modelo)
set.seed(20261110)
OUT <- file.path(KIT, "resultados")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
M <- "patologia_maxilar"
DEIS <- "egresos_deis"; GRD <- "grd"

anios_de <- function(f) { cu <- cmf_load("cubo"); sort(unique(cu$anio[cu$modulo == M & cu$fuente == f])) }
A_DEIS <- intersect(anios_de(DEIS), 2002:2100)          # INE desde 2002
A_GRD <- anios_de(GRD)
guardar <- function(x, nombre) { fwrite(x, file.path(OUT, paste0(nombre, ".csv"))); invisible(x) }
figura <- function(p, nombre, width = "2 col", height = NULL) {
  cmf_save(p, file.path(OUT, paste0(nombre, ".tiff")), width = width, height = height)
  cmf_save(p, file.path(OUT, paste0(nombre, ".png")), width = width, height = height, dpi = 200)
}
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
res <- character()                                       # líneas para resultados.md
nota <- function(...) res <<- c(res, paste0(...))

# 1. Tabla 1: características por fuente ---------------------------------------------------------------
# Los NA no se muestran: los porcentajes son sobre datos válidos y la pérdida va a tabla_s2 (métodos).
SIN_DATO <- c("Desconocida", "Desconocido", "Sin dato")
faltantes <- list()
pct <- function(q, col, etiqueta) {
  na <- is.na(q[[col]]) | !nzchar(trimws(q[[col]])) | q[[col]] %in% SIN_DATO     # el cubo trae "" para sin dato
  faltantes[[paste(etiqueta, col)]] <<- data.table(fuente = etiqueta, variable = col, n_sin_dato = sum(q$n[na], na.rm = TRUE),
                                                  pct_sin_dato = 100 * sum(q$n[na], na.rm = TRUE) / sum(q$n, na.rm = TRUE))
  x <- q[!na]; x[, pct := 100 * n / sum(n)]; x
}
tabla1 <- rbindlist(lapply(list(c(DEIS, "Hospitalización"), c(GRD, "Hospitalización"), c(GRD, "CMA")), function(fa) {
  f <- fa[1]; act <- fa[2]
  if (f == DEIS && act != "Hospitalización") return(NULL)
  yrs <- if (f == DEIS) A_DEIS else A_GRD
  if (!length(yrs)) return(NULL)
  arg <- list(M, fuente = f, years = yrs, actividad = act, suppress = FALSE)
  tot <- do.call(cmf_query, c(arg, list(by = character(0), metric = "conteo")))
  filas <- list(data.table(variable = "Egresos", categoria = "n", valor = fmt(tot$n, 0)))
  for (dim in c("subgrupo", "sexo", "grupo_edad", if (f == DEIS) "sector", "prevision")) {
    q <- pct(do.call(cmf_query, c(arg, list(by = dim, metric = "conteo"))), dim, paste(f, act))
    filas[[dim]] <- q[, .(variable = dim, categoria = get(dim), valor = sprintf("%s (%s%%)", fmt(n, 0), fmt(pct)))]
  }
  filas$clin <- data.table(
    variable = c("Estada media (días)", "% con 5 días o más", "% con pabellón", "Letalidad (%)",
                 if (f == GRD) c("Peso GRD medio", "Valor GRD medio por episodio (CLP)")),
    categoria = "",
    valor = c(fmt(tot$estada_media, 2), fmt(tot$pct_estada_5), fmt(tot$pct_pabellon), fmt(tot$letalidad_pct, 2),
              if (f == GRD) c(fmt(tot$peso_grd_medio, 3), fmt(tot$valor_grd_medio, 0))))
  out <- rbindlist(filas, fill = TRUE)
  out[, columna := paste(if (f == DEIS) "DEIS" else "GRD", act, paste0(min(yrs), "-", max(yrs)))]
  out
}))
guardar(dcast(tabla1, variable + categoria ~ columna, value.var = "valor", fill = ""), "tabla1_caracteristicas")
guardar(rbindlist(faltantes), "tabla_s2_datos_faltantes")

# 2. DEIS 2002-2025: tasas por 100.000 y tendencia segmentada (Joinpoint) ----------------------------
# Regresión log-lineal segmentada (binomial negativa, offset población), 0-3 quiebres por BIC, indicador de
# pandemia 2020-2021, CPA por tramo y AAPC con IC por bootstrap paramétrico (funciones.R).
jp_serie <- function(q, etiqueta) {
  d <- q[!is.na(n) & !is.na(denominador), .(anio, n, den = denominador)]
  if (nrow(d) < 8) return(NULL)
  jp <- joinpoint_nb(d, k_max = 3, min_seg = 4, B = B_BOOT)
  list(tabla = joinpoint_tabla(jp, etiqueta), ajuste = jp$ajuste[, serie := etiqueta], jp = jp)
}

if (length(A_DEIS)) {
  q_ag <- cmf_query(M, fuente = DEIS, years = A_DEIS, by = c("anio", "agrupacion"), metric = "cruda", suppress = FALSE)
  q_tot <- cmf_query(M, fuente = DEIS, years = A_DEIS, by = "anio", metric = "cruda", suppress = FALSE)
  guardar(rbind(q_tot[, .(serie = "Total", anio, n, denominador, tasa, tasa_li, tasa_ls)],
                q_ag[, .(serie = agrupacion, anio, n, denominador, tasa, tasa_li, tasa_ls)]), "tabla2_deis_tasas_anuales")
  series <- c(list(Total = jp_serie(q_tot, "Total")),
              lapply(split(q_ag, by = "agrupacion"), function(x) jp_serie(x, x$agrupacion[1])))
  # Por sector: conteos (la población INE no se divide por sector).
  q_sec <- cmf_query(M, fuente = DEIS, years = A_DEIS, by = c("anio", "sector"), metric = "conteo", suppress = FALSE)
  guardar(q_sec[, .(anio, sector, n)], "tabla3_deis_sector")
  # Sensibilidades del DEIS: sin D16.4 (incluye calota), con supernumerarios y quistes de tejidos blandos,
  # y estandarización por edad a la población chilena 2002-2025 (grupos del módulo).
  princ <- unlist(mod_get(cmf_module(M), "subgrupos_principales", DEIS))
  sens <- list(
    "Sin D16.4" = cmf_query(M, fuente = DEIS, years = A_DEIS, subgrupo = setdiff(princ, "Tumor benigno óseo craneofacial (D16.4)"),
                            by = "anio", metric = "cruda", suppress = FALSE),
    "Con K00.1 y K09.8" = cmf_query(M, fuente = DEIS, years = A_DEIS, subgrupo = c(princ, "Dientes supernumerarios", "Quistes de tejidos blandos orales"),
                                    by = "anio", metric = "cruda", suppress = FALSE))
  q_aj0 <- tryCatch(cmf_query(M, fuente = DEIS, years = A_DEIS, by = "anio", metric = "ajustada_chile", suppress = FALSE),
                    error = function(e) NULL)
  for (k in names(sens)) series[[paste("Sensibilidad:", k)]] <- jp_serie(sens[[k]], paste("Sensibilidad:", k))
  series <- Filter(Negate(is.null), series)
  tend <- rbindlist(lapply(series, `[[`, "tabla"), fill = TRUE)
  guardar(tend, "tabla4_tendencias_joinpoint")
  guardar(rbindlist(lapply(series, `[[`, "ajuste"), fill = TRUE), "tabla4c_joinpoint_ajuste")   # para la figura 1
  # Sensibilidad: la serie ajustada por edad (población chilena 2002-2025) con el mismo modelo, sobre
  # conteos esperados (tasa ajustada x población) para conservar la escala de conteos.
  if (!is.null(q_aj0) && sum(q_aj0$tasa > 0, na.rm = TRUE) >= 8) {
    qa <- merge(q_aj0[, .(anio, tasa)], q_tot[, .(anio, den = denominador)], by = "anio")
    qa[, n := round(tasa * den / 1e5)]
    s_aj <- jp_serie(qa[, .(anio, n, denominador = den)], "Sensibilidad: ajustada por edad (Chile)")
    if (!is.null(s_aj)) guardar(rbind(tend, s_aj$tabla, fill = TRUE), "tabla4_tendencias_joinpoint")
  }
  q_aj <- tryCatch(cmf_query(M, fuente = DEIS, years = A_DEIS, by = "anio", metric = "ajustada_chile", suppress = FALSE),
                   error = function(e) NULL)
  if (!is.null(q_aj)) guardar(q_aj[, .(anio, n, tasa, tasa_li, tasa_ls)], "tabla_s1_deis_ajustada_chile")

  # Figura 1: tasas observadas con IC 95% y ajuste Joinpoint por agrupación.
  aj <- rbindlist(lapply(series[unique(q_ag$agrupacion)], `[[`, "ajuste"))
  obs <- q_ag[, .(serie = agrupacion, anio, tasa, tasa_li, tasa_ls)]
  pal <- setNames(cmf_pal("jama", 2), unique(obs$serie))
  p1 <- ggplot(obs, aes(anio, tasa, colour = serie, fill = serie)) +
    annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = "grey93") +
    geom_ribbon(aes(ymin = tasa_li, ymax = tasa_ls), alpha = 0.15, colour = NA) +
    geom_point(size = 1.3) +
    geom_line(data = aj, aes(anio, 1e5 * tasa_ajustada), linewidth = 0.6) +
    scale_colour_manual(values = pal) + scale_fill_manual(values = pal, guide = "none") +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Egresos por 100.000 habitantes", colour = NULL,
         caption = paste0(cmf_fuente(q_ag), " Línea: regresión segmentada (Joinpoint, binomial negativa); sombra gris: 2020-2021.")) +
    cmf_theme()
  figura(p1, "figura1_deis_tendencia")
  p_sec <- ggplot(q_sec[sector %in% c("Público", "Privado")], aes(anio, n, colour = sector)) + geom_line(linewidth = 0.6) + geom_point(size = 1) +
    scale_colour_manual(values = cmf_pal("jama", 2)) + labs(x = NULL, y = "Egresos", colour = NULL, caption = cmf_fuente(q_sec)) +
    cmf_theme()
  figura(p_sec, "figura_s1_deis_sector", width = "1 col")

  t0 <- q_tot[anio == min(anio)]; t1 <- q_tot[anio == max(anio)]
  desc_jp <- function(tb) paste0(paste(tb[, sprintf("%d-%d CPA %s%% (%s a %s)", desde, hasta, fmt(cpa), fmt(cpa_li), fmt(cpa_ls))], collapse = "; "),
                                 "; AAPC ", fmt(tb$aapc[1]), "% (", fmt(tb$aapc_li[1]), " a ", fmt(tb$aapc_ls[1]), ")")
  nota("**DEIS ", min(A_DEIS), "-", max(A_DEIS), ".** ", fmt(sum(q_tot$n), 0), " egresos. Tasa ", fmt(t0$tasa, 2), " por 100.000 en ",
       t0$anio, " y ", fmt(t1$tasa, 2), " en ", t1$anio, ". Joinpoint total: ", desc_jp(tend[serie == "Total"]),
       "; RR 2020-2021 ", fmt(tend[serie == "Total"]$rr_pandemia[1], 2), ". Autocorrelación (Ljung-Box) p = ",
       fmt(tend[serie == "Total"]$ljung_box_p[1], 2), ".")
  for (k in setdiff(unique(tend$serie), "Total")) nota("- ", k, ": ", desc_jp(tend[serie == k]), ".")
  s <- q_sec[sector %in% c("Público", "Privado"), .(n = sum(n)), by = .(periodo = fifelse(anio <= 2010, "2002-2010", fifelse(anio <= 2019, "2011-2019", "2020-2025")), sector)]
  s[, pct := 100 * n / sum(n), by = periodo]
  nota("Sector privado: ", paste(s[sector == "Privado", sprintf("%s %s%%", periodo, fmt(pct))], collapse = "; "), ".")

  # "Privado" en el DEIS = establecimiento no perteneciente al SNSS (clínicas, pero también hospitales de las
  # FF.AA. y de Orden, mutuales y algunos universitarios). El sector es del prestador; la previsión, del
  # paciente: FONASA en un prestador privado es sobre todo Modalidad Libre Elección.
  q_sp <- cmf_query(M, fuente = DEIS, years = A_DEIS, by = c("anio", "sector", "prevision"), metric = "conteo", suppress = FALSE)
  q_sp <- q_sp[sector %in% c("Público", "Privado") & !is.na(prevision) & nzchar(prevision) & !prevision %in% SIN_DATO]
  q_sp[, periodo := fifelse(anio <= 2010, "2002-2010", fifelse(anio <= 2019, "2011-2019", "2020-2025"))]
  sp <- q_sp[, .(n = sum(n)), by = .(periodo, sector, prevision)][, pct_en_sector := 100 * n / sum(n), by = .(periodo, sector)]
  guardar(sp[order(periodo, sector, -n)], "tabla3b_deis_sector_prevision")
  mle <- sp[sector == "Privado" & prevision == "FONASA"]
  if (nrow(mle)) nota("FONASA dentro del sector privado (MLE): ", paste(mle[, sprintf("%s %s%%", periodo, fmt(pct_en_sector))], collapse = "; "), ".")

  # Tasas por beneficiario de FONASA e ISAPRE (opcional): data-small/beneficiarios_prevision.csv con columnas
  # anio, prevision (FONASA | ISAPRE), beneficiarios. Fuente sugerida: Superintendencia de Salud y FONASA.
  fb <- file.path(KIT, "datos", "beneficiarios_prevision.csv")
  if (file.exists(fb)) {
    ben <- fread(fb, encoding = "UTF-8")
    qp <- cmf_query(M, fuente = DEIS, years = A_DEIS, prevision = c("FONASA", "ISAPRE"), by = c("anio", "prevision"),
                    metric = "conteo", suppress = FALSE)
    tp_ <- merge(qp[, .(anio, prevision, n)], ben[, .(anio, prevision, den = beneficiarios)], by = c("anio", "prevision"))
    tp_[, `:=`(tasa = 1e5 * n / den, tasa_li = 1e5 * qchisq(0.025, 2 * n) / 2 / den, tasa_ls = 1e5 * qchisq(0.975, 2 * (n + 1)) / 2 / den)]
    guardar(tp_, "tabla3c_deis_tasa_por_beneficiario")
    jb <- rbindlist(lapply(split(tp_, by = "prevision"), function(x) jp_serie(x[, .(anio, n, denominador = den)], paste("Beneficiarios", x$prevision[1]))$tabla), fill = TRUE)
    guardar(jb, "tabla4b_joinpoint_por_prevision")
    for (k in unique(jb$serie)) nota("- ", k, ": ", desc_jp(jb[serie == k]), ".")
  }
}

# 3. GRD: hospitalización vs CMA ------------------------------------------------------------------
if (length(A_GRD)) {
  q_act <- cmf_query(M, fuente = GRD, years = A_GRD, by = c("anio", "actividad"), metric = "conteo", suppress = FALSE)
  q_act[, pct := 100 * n / sum(n), by = anio]
  guardar(q_act[, .(anio, actividad, n, pct, estada_media, pct_pabellon, valor_grd_medio)], "tabla5_grd_actividad")
  q_act_ag <- cmf_query(M, fuente = GRD, years = A_GRD, by = c("anio", "agrupacion", "actividad"), metric = "conteo", suppress = FALSE)
  q_act_ag[, pct_cma := 100 * n / sum(n), by = .(anio, agrupacion)]
  guardar(q_act_ag[actividad == "CMA", .(anio, agrupacion, n_cma = n, pct_cma)], "tabla6_grd_pct_cma")
  p2 <- ggplot(q_act, aes(factor(anio), n, fill = actividad)) + geom_col(width = 0.7) +
    scale_fill_manual(values = cmf_pal("jama", 2), labels = c(CMA = "Cirugía mayor ambulatoria", "Hospitalización" = "Hospitalización")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05)), labels = function(x) fmt(x, 0)) +
    labs(x = NULL, y = "Egresos GRD", fill = NULL, caption = cmf_fuente(q_act)) + cmf_theme()
  figura(p2, "figura2_grd_actividad", width = "1 col")
  # Tasas GRD por 100.000 beneficiarios FONASA (estándar OMS); con población INE como sensibilidad.
  q_gt <- con_pob(POB_GRD, cmf_query(M, fuente = GRD, years = A_GRD, by = "anio", metric = "ajustada", suppress = FALSE))
  q_gc <- con_pob(POB_GRD, cmf_query(M, fuente = GRD, years = A_GRD, by = "anio", metric = "cruda", suppress = FALSE))
  q_gi <- con_pob("INE", cmf_query(M, fuente = GRD, years = A_GRD, by = "anio", metric = "ajustada", suppress = FALSE))
  t7 <- merge(q_gt[, .(anio, n, tasa_ajustada = tasa, tasa_ajustada_li = tasa_li, tasa_ajustada_ls = tasa_ls, valor_grd, valor_grd_medio)],
              q_gc[, .(anio, tasa_cruda = tasa, tasa_cruda_li = tasa_li, tasa_cruda_ls = tasa_ls, poblacion = denominador)], by = "anio")
  t7 <- merge(t7, q_gi[, .(anio, tasa_ajustada_ine = tasa)], by = "anio")
  t7[, denominador := POB_GRD]
  guardar(t7, "tabla7_grd_tasa_ajustada_valor")
  if (!is.null(GEO_FON) && "nivel_geografico" %in% names(GEO_FON) && any(GEO_FON$nivel_geografico != "comuna"))
    nota("(Población FONASA sin comuna en ", paste(GEO_FON[nivel_geografico != "comuna", sprintf("%d [%s]", anio, sub(" .*", "", nivel_geografico))], collapse = ", "),
         ": totales FONASA exactos, reparto entre Servicios con estructura INE. Las tasas nacionales no cambian; el análisis territorial usa ",
         "años con comuna si los hay.)")
  if (POB_GRD == "INE") nota("(Sin datos/poblacion_fonasa.csv.gz: las tasas GRD usan población INE. Corre R/fonasa.R con los archivos de beneficiarios.)")
  # Valor GRD por subgrupo y actividad (estructura de precios del pipeline, CLP reales).
  q_val <- cmf_query(M, fuente = GRD, years = A_GRD, by = c("subgrupo", "actividad"), metric = "conteo", suppress = FALSE)
  guardar(q_val[, .(subgrupo, actividad, n, estada_media, peso_grd_medio, valor_grd_medio, valor_grd)], "tabla8_grd_valor_subgrupo")
  ult <- max(A_GRD); x <- q_act[anio == ult]
  nota("**GRD ", min(A_GRD), "-", ult, ".** ", fmt(sum(q_act$n), 0), " egresos; en ", ult, " la CMA fue ", fmt(x[actividad == "CMA"]$pct),
       "% (", fmt(x[actividad == "CMA"]$n, 0), " de ", fmt(sum(x$n), 0), "). Tasa ajustada ", ult, ": ",
       fmt(q_gt[anio == ult]$tasa, 2), " por 100.000 ", if (POB_GRD == "FONASA") "beneficiarios FONASA" else "habitantes (INE)",
       " (IC 95% ", fmt(q_gt[anio == ult]$tasa_li, 2), "-", fmt(q_gt[anio == ult]$tasa_ls, 2), "); ", min(A_GRD), ": ",
       fmt(q_gt[anio == min(A_GRD)]$tasa, 2), ". Con población INE: ", fmt(q_gi[anio == min(A_GRD)]$tasa, 2), " y ", fmt(q_gi[anio == ult]$tasa, 2),
       ". Valor GRD total ", ult, ": CLP ", fmt(q_gt[anio == ult]$valor_grd / 1e6, 0), " millones.")

  # DEIS público vs GRD hospitalización en años comunes: cuánta actividad pública ve el DEIS.
  comunes <- intersect(A_DEIS, A_GRD)
  if (length(comunes)) {
    dp <- cmf_query(M, fuente = DEIS, years = comunes, sector = "Público", by = "anio", metric = "conteo", suppress = FALSE)
    cmp <- merge(dp[, .(anio, deis_publico = n)], dcast(q_act, anio ~ actividad, value.var = "n"), by = "anio")
    cmp[, `:=`(cobertura_deis_sobre_grd_total = 100 * deis_publico / (Hospitalización + CMA),
               deis_publico_sobre_grd_hosp = deis_publico / Hospitalización, pct_cma_grd = 100 * CMA / (Hospitalización + CMA))]
    guardar(cmp, "tabla9_deis_publico_vs_grd")
    # La razón DEIS/GRD total también cae porque GRD suma hospitales con los años: el indicador robusto es la
    # proporción de CMA (que el DEIS no ve) en un panel fijo de hospitales (tabla7b).
    nota("DEIS público / GRD hospitalización: ", paste(cmp[, sprintf("%d %s", anio, fmt(deis_publico_sobre_grd_hosp, 2))], collapse = "; "),
         " (>1: el DEIS público incluye hospitales que no codifican GRD). El DEIS no registra la CMA, que en GRD fue ",
         fmt(cmp[anio == min(anio)]$pct_cma_grd), "% en ", min(cmp$anio), " y ", fmt(cmp[anio == max(anio)]$pct_cma_grd), "% en ", max(cmp$anio), ".")
  }

  # 4. Variación entre Servicios de Salud (residencia) ------------------------------------------------
  # Estandarización indirecta por edad quinquenal y sexo, funnel plot (límites de Poisson 95% y 99,8%),
  # estadísticos de variación de áreas pequeñas (razón extrema, SCV) y regresión binomial negativa ecológica
  # de observados (offset esperados) sobre dotación CMF y lista de espera quirúrgica (módulo de oferta).
  # Años con comuna de residencia y edad exacta: GRD 2025 solo trae provincia y tramo de edad.
  a_terr <- tail(A_GRD[A_GRD <= 2024], 3)
  if (POB_GRD == "FONASA" && !is.null(GEO_FON) && "nivel_geografico" %in% names(GEO_FON)) {
    malos <- GEO_FON[nivel_geografico != "comuna"]$anio
    if (any(a_terr %in% malos)) nota("(Ojo: los años territoriales ", paste(intersect(a_terr, malos), collapse = ", "),
                                     " no tienen comuna en FONASA: sus razones estandarizadas por Servicio dependen del reparto INE.)")
  }
  if (length(a_terr)) {
    q_sa <- cmf_query(M, fuente = GRD, years = a_terr, by = c("servicio_salud", "grupo_edad_5", "sexo"), metric = "conteo", suppress = FALSE)
    q_sa <- q_sa[sexo %in% c("Hombre", "Mujer")]
    pob <- con_pob(POB_GRD, cmf_load("poblacion"))[anio %in% a_terr & sexo %in% c("Hombre", "Mujer")]
    pob_ine <- con_pob("INE", cmf_load("poblacion"))[anio %in% a_terr & sexo %in% c("Hombre", "Mujer")]
    sa <- small_area(q_sa, pob)
    of <- cmf_load("oferta_servicios")
    if (!is.null(of)) sa <- merge(sa, of[, .(servicio_salud = as.integer(servicio_salud_id), nombre = nombre_servicio_salud, fte_por_100000,
                                             cirugias_por_100000, cirugias_mediana_dias)], by = "servicio_salud", all.x = TRUE)
    if (!"nombre" %in% names(sa)) sa[, nombre := as.character(servicio_salud)]
    guardar(sa[order(-re)], "tabla10_servicio_salud_razon_estandarizada")
    va <- variacion_areas(sa)
    # Misma medida por actividad: si la variación se concentra en la CMA, refleja dónde se registra la cirugía
    # oral en pabellón como GRD más que diferencias de necesidad o acceso.
    va_act <- rbindlist(lapply(c("Hospitalización", "CMA"), function(a) {
      qa <- cmf_query(M, fuente = GRD, years = a_terr, actividad = a, by = c("servicio_salud", "grupo_edad_5", "sexo"), metric = "conteo", suppress = FALSE)
      sa_a <- small_area(qa[sexo %in% c("Hombre", "Mujer")], pob)
      cbind(actividad = a, variacion_areas(sa_a), fuera_99_8 = sum(sa_a[E >= 10]$fuera == "Fuera 99,8%"))
    }))
    # Sensibilidades: población INE como denominador y sin el hospital atípico (casos locales).
    sa_ine <- small_area(q_sa, pob_ine)
    va_sens <- list(cbind(actividad = "Sensibilidad: población INE", variacion_areas(sa_ine), fuera_99_8 = sum(sa_ine$fuera == "Fuera 99,8%")))
    fc <- list.files(file.path(RAIZ, "data-casos"), "^casos_grd_.*\\.csv(\\.gz)?$", full.names = TRUE)
    if (length(fc)) {
      princ_g0 <- unlist(mod_get(cmf_module(M), "subgrupos_principales", GRD))
      c0 <- rbindlist(lapply(fc, fread, colClasses = list(character = c("cod_hospital", "grupo_edad_5", "subgrupo"))), fill = TRUE)
      c0 <- c0[modulo == M & subgrupo %in% princ_g0 & anio %in% a_terr & sexo %in% c("Hombre", "Mujer")]
      q_sin <- c0[as.character(cod_hospital) != HOSP_ATIPICO, .(n = .N), by = .(servicio_salud, grupo_edad_5, sexo)]
      sa_sin <- small_area(q_sin, pob)
      va_sens[[2]] <- cbind(actividad = paste("Sensibilidad: sin hospital", HOSP_ATIPICO), variacion_areas(sa_sin),
                            fuera_99_8 = sum(sa_sin$fuera == "Fuera 99,8%"))
    }
    va_all <- rbindlist(c(list(cbind(actividad = "Hospitalización + CMA", va, fuera_99_8 = sum(sa$fuera == "Fuera 99,8%")), va_act), va_sens), fill = TRUE)
    va_all[, denominador := fifelse(grepl("INE", actividad), "INE", POB_GRD)]
    guardar(va_all, "tabla10b_variacion_areas")
    pf <- funnel_plot(sa) + labs(caption = paste0("GRD ", min(a_terr), "-", max(a_terr), ". Servicio de Salud de residencia;\nestandarización indirecta por edad y sexo.")) +
      cmf_theme() + theme(legend.position = "bottom", legend.box = "vertical", legend.margin = margin(0, 0, 0, 0))
    figura(pf, "figura3_funnel_servicio_salud", width = "1 col", height = 80)
    q_ss <- con_pob(POB_GRD, cmf_query(M, fuente = GRD, years = a_terr, by = "servicio_salud", metric = "ajustada", suppress = TRUE))
    p3 <- tryCatch(cmf_plot_map(q_ss), error = function(e) cmf_plot_bars(q_ss))
    figura(p3, "figura_s2_mapa_servicio_salud", width = "1 col")
    fuera <- sa[fuera == "Fuera 99,8%"]
    nota("Servicios de Salud (GRD ", min(a_terr), "-", max(a_terr), "): razón estandarizada de ", fmt(min(sa$re), 2), " a ", fmt(max(sa$re), 2),
         "; razón extrema ", fmt(va$razon_extrema, 1), ", SCV x100 = ", fmt(va$scv_x100, 1), ". Fuera del límite 99,8%: ",
         nrow(fuera), " de ", nrow(sa), " (", paste(head(fuera[order(-re)]$nombre, 6), collapse = ", "), "). Denominador: ", POB_GRD, ". ",
         paste(va_all[-1, sprintf("%s: SCV x100 = %s, razón extrema %s, P90/P10 %s, %d fuera de 99,8%%", actividad, fmt(scv_x100, 1),
                                  fmt(razon_extrema, 1), fmt(p90_p10, 1), fuera_99_8)], collapse = "; "), ".")
    # Regresión ecológica (n = Servicios): RR por +1 FTE CMF por 100.000 y por +100 cirugías en espera por 100.000.
    eco <- sa[!is.na(fte_por_100000) & !is.na(cirugias_por_100000) & E > 0]
    if (nrow(eco) >= 10) {
      ajusta_eco <- function(x, etiqueta) {
        m <- tryCatch(MASS::glm.nb(O ~ fte_por_100000 + I(cirugias_por_100000 / 100) + offset(log(E)), data = x),
                      error = function(e) stats::glm(O ~ fte_por_100000 + I(cirugias_por_100000 / 100) + offset(log(E)), family = quasipoisson(), data = x))
        cf <- coef(summary(m))[-1, , drop = FALSE]
        data.table(modelo = etiqueta, termino = c("FTE CMF por 100.000 (+1)", "Cirugías en espera por 100.000 (+100)"),
                   rr = exp(cf[, 1]), rr_li = exp(cf[, 1] - 1.96 * cf[, 2]), rr_ls = exp(cf[, 1] + 1.96 * cf[, 2]), p = cf[, 4], n_areas = nrow(x))
      }
      te <- rbind(ajusta_eco(eco, "Todos los Servicios"), ajusta_eco(eco[fuera != "Fuera 99,8%" | re < 1], "Sin valores altos fuera de 99,8%"))
      guardar(te, "tabla10c_regresion_ecologica_oferta")
      r1 <- te[modelo == "Todos los Servicios"][1]
      nota("Regresión ecológica (", r1$n_areas, " Servicios): RR por +1 FTE CMF/100.000 = ", fmt(r1$rr, 2), " (", fmt(r1$rr_li, 2), "-", fmt(r1$rr_ls, 2),
           "); sin los valores altos atípicos: ", fmt(te[modelo != "Todos los Servicios"][1]$rr, 2), ".")
    }
  }
}

# 5. Edad y sexo (DEIS y GRD, último trienio) --------------------------------------------------------
edad <- rbindlist(lapply(c(DEIS, GRD), function(f) {
  yrs <- tail(if (f == DEIS) A_DEIS else A_GRD, 3)
  if (!length(yrs)) return(NULL)
  q <- con_pob(if (f == GRD) POB_GRD else "INE", cmf_query(M, fuente = f, years = yrs, by = c("grupo_edad", "sexo"), metric = "cruda", suppress = FALSE))
  q[, .(fuente = f, denominador = if (f == GRD) POB_GRD else "INE", anios = paste0(min(yrs), "-", max(yrs)), grupo_edad, sexo, n, tasa, tasa_li, tasa_ls)]
}))
if (nrow(edad)) guardar(edad[sexo %in% c("Hombre", "Mujer") & !is.na(grupo_edad) & nzchar(grupo_edad)], "tabla11_edad_sexo")

# 6. Procedimientos (GRD, casos clasificados locales) --------------------------------------------------
# Primer procedimiento del egreso agrupado con dictionaries/cie9mc_procedimientos.csv (módulo
# patologia_maxilar). No va a la app.
casos_f <- list.files(file.path(RAIZ, "data-casos"), "^casos_grd_.*\\.csv(\\.gz)?$", full.names = TRUE)
if (length(casos_f)) {
  cs <- rbindlist(lapply(casos_f, fread, colClasses = list(character = c("procedimientos_txt", "subgrupo", "actividad"))),
                  fill = TRUE)[modulo == M]
  pr <- fread(file.path(RAIZ, "dictionaries", "cie9mc_procedimientos.csv"), colClasses = "character", encoding = "UTF-8")[modulo == M]
  pr[, norm := toupper(gsub("[^A-Za-z0-9]", "", codigo))]
  p1c <- toupper(gsub("[^A-Za-z0-9]", "", sub("\\|.*$", "", cs$procedimientos_txt)))
  grupo <- rep(NA_character_, length(p1c))
  for (L in sort(unique(nchar(pr$norm)), decreasing = TRUE)) {
    i <- is.na(grupo) & nchar(p1c) >= L
    grupo[i] <- pr$grupo[match(substr(p1c[i], 1, L), pr$norm)]
  }
  grupo[is.na(grupo) & nzchar(p1c)] <- "Otro"; grupo[is.na(grupo)] <- "Sin procedimiento"
  cs[, grupo_proc := grupo]
  tp <- cs[, .N, by = .(subgrupo, grupo_proc)][, pct := 100 * N / sum(N), by = subgrupo][order(subgrupo, -N)]
  tp[N < 5, `:=`(N = NA, pct = NA)]                        # supresión como en la app
  guardar(tp, "tabla12_grd_procedimiento_principal")

  # Concentración por hospital: la CMA de estos códigos depende de cómo cada hospital registra la cirugía
  # oral en pabellón (GRD vs. REM ambulatorio). Una variación territorial extrema puede ser de registro.
  princ_g <- unlist(mod_get(cmf_module(M), "subgrupos_principales", GRD))
  ch <- cs[subgrupo %in% princ_g & !is.na(cod_hospital), .(n = .N, n_cma = sum(actividad == "CMA")), by = .(anio, cod_hospital)]
  ch[, `:=`(pct_nacional = 100 * n / sum(n), pct_cma = 100 * n_cma / n), by = anio]
  data.table::setorder(ch, anio, -n)
  ch[, rango := seq_len(.N), by = anio]
  conc <- ch[, .(hospitales = .N, top1_pct = pct_nacional[1], top5_pct = sum(pct_nacional[rango <= 5]),
                 hospitales_80pct = which(cumsum(pct_nacional) >= 80)[1]), by = anio]
  guardar(ch[rango <= 10], "tabla13_grd_hospitales_top10")
  guardar(conc, "tabla14_grd_concentracion")

  # Panel balanceado: GRD suma hospitales con los años (y un hospital concentró un cuarto de los egresos en 2024), así que el
  # crecimiento de egresos y de la CMA se mide también en los hospitales con casos todos los años, y sin el atípico.
  cp <- cs[subgrupo %in% princ_g & !is.na(cod_hospital)]
  cp[, cod_hospital := as.character(cod_hospital)]
  panel <- cp[, .(k = uniqueN(anio)), by = cod_hospital][k == uniqueN(cp$anio)]$cod_hospital
  resumen <- function(x, etiqueta) x[, .(serie = etiqueta, n = .N, pct_cma = 100 * mean(actividad == "CMA"), hospitales = uniqueN(cod_hospital)), by = anio]
  t7b <- rbind(resumen(cp, "Todos los hospitales"), resumen(cp[cod_hospital %in% panel], "Panel balanceado"),
               resumen(cp[cod_hospital != HOSP_ATIPICO], paste("Sin hospital", HOSP_ATIPICO)),
               resumen(cp[cod_hospital %in% panel & cod_hospital != HOSP_ATIPICO], paste("Panel balanceado sin", HOSP_ATIPICO)))
  setorder(t7b, serie, anio)
  guardar(t7b, "tabla7b_grd_panel_balanceado")
  pb <- t7b[serie == "Panel balanceado"]; pa <- t7b[serie == "Todos los hospitales"]; ps <- t7b[serie == paste("Panel balanceado sin", HOSP_ATIPICO)]
  a0 <- min(pb$anio); a1 <- max(pb$anio)
  cambio <- function(z) 100 * (z[anio == a1]$n / z[anio == a0]$n - 1)
  nota("Panel balanceado (", length(panel), " de ", uniqueN(cp$cod_hospital), " hospitales con casos todos los años): egresos ", a0, "-", a1, " ",
       fmt(cambio(pb)), "% (todos los hospitales: ", fmt(cambio(pa)), "%; panel sin ", HOSP_ATIPICO, ": ", fmt(cambio(ps)), "%). CMA en el panel: ",
       fmt(pb[anio == a0]$pct_cma), "% a ", fmt(pb[anio == a1]$pct_cma), "%.")
  u <- conc[anio == max(anio)]
  nota("Concentración GRD ", u$anio, ": ", u$hospitales, " hospitales; el primero aporta ", fmt(u$top1_pct), "% y los cinco primeros ",
       fmt(u$top5_pct), "%; ", u$hospitales_80pct, " hospitales concentran el 80%.")

  # ¿La CMA depende del paciente o del hospital? Logístico mixto con intercepto aleatorio por hospital.
  mm <- tryCatch(mor_cma(cs[subgrupo %in% princ_g]), error = function(e) { message("Modelo mixto: ", conditionMessage(e)); NULL })
  if (!is.null(mm)) {
    guardar(mm$or, "tabla15_cma_or_ajustados")
    guardar(data.table(n = mm$n, hospitales = mm$hospitales, varianza_hospital = mm$sigma2, mor = mm$mor, mor_li = mm$mor_li,
                       mor_ls = mm$mor_ls, icc = mm$icc, lrt = mm$lrt, lrt_p = mm$lrt_p), "tabla16_cma_variacion_hospital")
    guardar(mm$hospital, "tabla_s3_cma_efecto_hospital")
    h <- data.table::copy(mm$hospital)[, orden := seq_len(.N)]
    pc <- ggplot(h, aes(orden, efecto)) + geom_hline(yintercept = 0, linewidth = 0.3) +
      geom_errorbar(aes(ymin = efecto - 1.96 * se, ymax = efecto + 1.96 * se), width = 0, linewidth = 0.3, colour = "grey55") +
      geom_point(size = 1.2, colour = cmf_pal("jama", 1)) +
      labs(x = "Hospitales (ordenados)", y = "Efecto del hospital (log-odds)",
           caption = paste0("CMA vs hospitalización. Modelo logístico mixto ajustado por\nsubgrupo, edad, sexo, previsión y año. MOR = ", fmt(mm$mor, 1), ".")) +
      cmf_theme() + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
    figura(pc, "figura4_cma_efecto_hospital", width = "1 col")
    nota("CMA vs hospitalización (", fmt(mm$n, 0), " egresos, ", mm$hospitales, " hospitales): MOR = ", fmt(mm$mor, 1),
         if (!is.na(mm$mor_li)) paste0(" (IC 95% ", fmt(mm$mor_li, 1), "-", fmt(mm$mor_ls, 1), ")"), "; ICC latente = ", fmt(mm$icc, 2),
         ". Mide heterogeneidad no explicada entre hospitales; no es comparable directamente con los OR de los pacientes.")
  }
}

# 7. Métodos, cita y resultados -------------------------------------------------------------------------
if (length(A_DEIS)) writeLines(cmf_methods(q_tot), file.path(OUT, "metodos_deis.txt"))
if (length(A_GRD)) writeLines(cmf_methods(q_gt), file.path(OUT, "metodos_grd.txt"))
origen <- tryCatch(jsonlite::read_json(file.path(DATOS, "ORIGEN.json")), error = function(e) list())
writeLines(c("# Patología quirúrgica maxilar: resultados principales", "",
             paste0("Versión de datos: ", cmf_version(), "; importados al kit: ", origen$importado %||% "s/i",
                    ". Análisis: ", Sys.Date(), "."), "", res, "",
             paste0("Cita: ", cmf_cite())), file.path(OUT, "resultados.md"))
cat(paste(res, collapse = "\n\n"), "\n")
