#!/usr/bin/env Rscript
# Análisis agregados en la revisión del artículo (Medicina Oral, diciembre 2026) ------------------------
# Uso, desde la raíz del repositorio y después de analisis.R:  Rscript articulos/patologia_maxilar/R/revision.R
# Todas las tablas van a articulos/patologia_maxilar/resultados/ con el prefijo rev_.

suppressPackageStartupMessages({ library(data.table); library(MASS) })
if (!isTRUE(l10n_info()[["UTF-8"]])) stop("R no está en UTF-8", call. = FALSE)
KIT <- file.path("articulos", "patologia_maxilar"); OUT <- file.path(KIT, "resultados"); OBS <- file.path("inst", "extdata")
source(file.path(KIT, "R", "funciones.R"), encoding = "UTF-8")
guardar <- function(x, n) { fwrite(x, file.path(OUT, paste0("rev_", n, ".csv"))); cat("\n==", n, "\n"); print(x) }
PR <- c("Dientes incluidos e impactados", "Quistes de los maxilares", "Tumores benignos de los maxilares",
        "Tumor benigno óseo craneofacial (D16.4)")
ATIPICO <- "126100"   # Magallanes
cs <- rbindlist(lapply(list.files("data-casos", "^casos_grd_[0-9]{4}\\.csv", full.names = TRUE), fread, encoding = "UTF-8",
                       colClasses = list(character = c("cod_hospital", "grupo_edad_5", "procedimientos_txt"))), fill = TRUE)
cs <- cs[modulo == "patologia_maxilar" & subgrupo %in% PR]
cubo <- fread(file.path(OBS, "cubo.csv.gz"), encoding = "UTF-8")
d <- cubo[fuente == "egresos_deis" & modulo == "patologia_maxilar" & subgrupo %in% PR & anio >= 2002]
pob <- fread(file.path(OBS, "poblacion.csv.gz"), encoding = "UTF-8")
fon <- fread(file.path(KIT, "datos", "poblacion_fonasa.csv.gz"), encoding = "UTF-8")
cpa <- function(f, k = 2, q = qnorm(.975)) { b <- coef(summary(f))[k, ]; 100 * (exp(b[1] + c(0, -q, q) * b[2]) - 1) }

# 1. DEIS: edad faltante y uso de pabellón por año ------------------------------------------------------
guardar(d[, .(n = sum(n), sin_edad = sum(n[is.na(grupo_edad) | grupo_edad == ""]), con_campo_pabellon = sum(n_con_pabellon),
              pabellon = sum(n_pabellon)), by = anio][order(anio)][, `:=`(pct_sin_edad = round(100 * sin_edad / n, 1),
              pct_pabellon = round(100 * pabellon / con_campo_pabellon, 1))], "deis_completitud")

# 2. DEIS 2016-2019: todos los egresos y solo con pabellón ----------------------------------------------
den <- pob[, .(den = sum(poblacion)), by = anio]
guardar(rbindlist(lapply(list(Todos = PR, `Dientes incluidos` = PR[1]), function(s) {
  x <- merge(d[subgrupo %in% s & anio %in% 2016:2019, .(todos = sum(n), pabellon = sum(n_pabellon)), by = anio], den, by = "anio")
  rbindlist(lapply(c("todos", "pabellon"), function(v) {
    r <- cpa(glm.nb(as.formula(paste(v, "~ anio + offset(log(den))")), data = x)); data.table(egresos = v, cpa = r[1], li = r[2], ls = r[3]) }))
}), idcol = "diagnosticos"), "deis_tendencia_pabellon")

# 3. Panel balanceado: tendencia de episodios 2019-2025 -------------------------------------------------
panel <- cs[, uniqueN(anio), by = cod_hospital][V1 == uniqueN(cs$anio)]$cod_hospital
pc <- cs[cod_hospital %in% panel]
guardar(rbindlist(lapply(list(`Panel, total` = pc, `Panel, hospitalización` = pc[actividad == "Hospitalización"],
    `Panel, CMA` = pc[actividad == "CMA"], `Panel sin 126100` = pc[cod_hospital != ATIPICO], `Todos los hospitales` = cs), function(z) {
  y <- z[, .N, by = anio][order(anio)][, `:=`(t = anio - 2019, pand = as.integer(anio %in% 2020:2021))]
  a <- cpa(glm.nb(N ~ t + pand, data = y)); b <- cpa(glm(N ~ t + pand, data = y, family = quasipoisson), q = qt(.975, nrow(y) - 3))
  data.table(n_2019 = y$N[1], n_2025 = y$N[nrow(y)], cpa = a[1], li = a[2], ls = a[3], cpa_qp = b[1], li_qp = b[2], ls_qp = b[3])
}), idcol = "serie"), "panel_tendencia")

# 4. Variación entre Servicios de Salud, GRD 2022-2024 --------------------------------------------------
AT <- 2022:2024; sx <- c("Hombre", "Mujer")
va <- function(z, p) {
  sa <- small_area(z[anio %in% AT & sexo %in% sx, .(n = .N), by = .(servicio_salud, grupo_edad_5, sexo)], p[anio %in% AT & sexo %in% sx])
  cbind(variacion_areas(sa), episodios = sum(sa[E >= 10]$O), fuera_99_8 = sum(sa[E >= 10]$fuera == "Fuera 99,8%"))
}
h <- cs$actividad == "Hospitalización"; s <- cs$cod_hospital != ATIPICO; f <- cs$prevision %in% "FONASA"
guardar(rbindlist(list(Total = va(cs, fon), Hospitalización = va(cs[h], fon), CMA = va(cs[!h], fon), `Población INE` = va(cs, pob),
  `Solo FONASA` = va(cs[f], fon), `Sin 126100, total` = va(cs[s], fon), `Sin 126100, hospitalización` = va(cs[s & h], fon),
  `Sin 126100, CMA` = va(cs[s & !h], fon), `Sin 126100, solo FONASA` = va(cs[s & f], fon)), idcol = "analisis", fill = TRUE), "variacion_servicios")

# 5. Regresión ecológica: sensibilidades ----------------------------------------------------------------
sa <- fread(file.path(OUT, "tabla10_servicio_salud_razon_estandarizada.csv"), encoding = "UTF-8")
alto <- sa$fuera == "Fuera 99,8%" & sa$re >= 1; oh <- grepl("Higgins", sa$nombre); mag <- sa$servicio_salud == 26
eco <- function(x, fm = O ~ fte_por_100000 + I(cirugias_por_100000 / 100)) {
  b <- coef(summary(glm.nb(update(fm, . ~ . + offset(log(E))), data = x)))[-1, , drop = FALSE]
  data.table(n = nrow(x), termino = rownames(b), rr = exp(b[, 1]), li = exp(b[, 1] - 1.96 * b[, 2]), ls = exp(b[, 1] + 1.96 * b[, 2]), p = b[, 4])
}
guardar(rbindlist(list(Principal = eco(sa), `Sin razones altas` = eco(sa[!alto]), `Sin Magallanes` = eco(sa[!mag]), `Sin O'Higgins` = eco(sa[!oh]),
  `Sin O'Higgins ni razones altas` = eco(sa[!oh & !alto]), `Sin O'Higgins ni Magallanes` = eco(sa[!oh & !mag]),
  `Solo dotación` = eco(sa, O ~ fte_por_100000), `Solo lista de espera` = eco(sa, O ~ I(cirugias_por_100000 / 100))), idcol = "modelo"), "regresion_ecologica")

# 6. Modelo mixto de CMA: sensibilidades (varios minutos) ------------------------------------------------
mix <- list(Principal = mor_cma(cs), `Sin previsión desconocida` = mor_cma(cs[prevision != "Desconocida"]),
  `Con número de procedimientos` = mor_cma(copy(cs)[, nproc := factor(pmin(n_proc, 3))], "subgrupo + grupo_edad + sexo + fonasa + nproc + factor(anio)"),
  `Sin 126100` = mor_cma(cs[cod_hospital != ATIPICO]))
guardar(rbindlist(lapply(mix, function(m) { o <- m$or[termino == "fonasa"]
  data.table(n = m$n, hospitales = m$hospitales, mor = m$mor, li = m$mor_li, ls = m$mor_ls, icc = m$icc, or_fonasa = o$or, or_li = o$or_li, or_ls = o$or_ls) }),
  idcol = "modelo"), "modelo_mixto")

# 7. DEIS hasta 2024 (sin el último año) ----------------------------------------------------------------
set.seed(20261110); aj <- fread(file.path(OUT, "tabla4c_joinpoint_ajuste.csv"), encoding = "UTF-8")
guardar(rbindlist(lapply(c("Total", names(table(aj$serie))[grepl("^(Dientes|Lesiones)", names(table(aj$serie)))]), function(k)
  joinpoint_tabla(joinpoint_nb(aj[serie == k & anio <= 2024, .(anio, n, den)], B = as.integer(Sys.getenv("CMF_BOOT", "1999"))), k)), fill = TRUE), "joinpoint_hasta_2024")
