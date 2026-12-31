#!/usr/bin/env Rscript
# Artículo de presentación de la plataforma (Diseases, MDPI) ------------------------------------------------
# Genera las cifras de las Tablas 2 y 3 y de los suplementarios desde las tablas publicadas del observatorio
# (inst/extdata/) y los casos GRD clasificados (data-casos/). Uso, desde la raíz del repositorio:
#   Rscript articulos/plataforma_diseases/R/analisis.R
suppressPackageStartupMessages(library(data.table))
if (!isTRUE(l10n_info()[["UTF-8"]])) stop("R no está en UTF-8", call. = FALSE)
RAIZ <- normalizePath(".")
OUT <- file.path(RAIZ, "articulos", "plataforma_diseases", "resultados")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
guardar <- function(x, nombre) { fwrite(x, file.path(OUT, paste0(nombre, ".csv"))); invisible(x) }
cubo <- fread(file.path(RAIZ, "inst", "extdata", "cubo.csv.gz"), encoding = "UTF-8")
mods <- yaml::read_yaml(file.path(RAIZ, "config", "modules.yml"))$modulos
names(mods) <- vapply(mods, `[[`, "", "id")
CLIN <- c("trauma", "infecciones", "fisuras", "craneosinostosis", "patologia_maxilar", "atm", "anomalias_dentofaciales", "cancer_oral")
princ <- function(m, f) { p <- mods[[m]]$subgrupos_principales; if (is.list(p) && !is.null(names(p))) unlist(p[[f]]) else unlist(p) }

# Tabla 2 y S4: registros por módulo y fuente, definición por defecto y todos los subgrupos ---------------------
t2 <- rbindlist(lapply(CLIN, function(m) rbindlist(lapply(c("egresos_deis", "grd", "defunciones_deis"), function(f) {
  s <- cubo[modulo == m & fuente == f]
  if (!nrow(s)) return(NULL)
  p <- princ(m, f)
  d <- if (length(p)) s[subgrupo %in% p] else s
  data.table(modulo = m, fuente = f, anios = paste(range(s$anio), collapse = "-"), defecto = sum(d$n), todos = sum(s$n))
}))))
t2[, sensibilidad := todos - defecto]
guardar(t2, "tabla2_conteos_modulo")
# Solapamiento: la luxación aguda de la ATM (S03.0, diagnóstico principal) hospitalizada en GRD también cuenta en
# trauma GRD (S03.0 en cualquier posición, solo hospitalización). En el DEIS los módulos usan el diagnóstico
# principal y sus códigos no se repiten, así que no se solapan.
sol <- cubo[modulo == "atm" & fuente == "grd" & subgrupo == "Luxación aguda de la ATM" & actividad == "Hospitalización", sum(n)]
tot <- t2[, .(defecto = sum(defecto)), by = fuente]
tot[fuente == "grd", distintos := defecto - sol]; tot[fuente != "grd", distintos := defecto]
guardar(cbind(tot, solapamiento_grd = sol), "tabla2_totales")

# S3: datos faltantes por fuente y variable (definiciones por defecto) -----------------------------------------
base <- rbindlist(lapply(CLIN, function(m) rbindlist(lapply(unique(t2[modulo == m]$fuente), function(f) {
  p <- princ(m, f); s <- cubo[modulo == m & fuente == f]; if (length(p)) s[subgrupo %in% p] else s }))), fill = TRUE)
SIN <- c("", "Desconocido", "Desconocida", "Sin dato", "Ignorado")
falt <- rbindlist(lapply(unique(base$fuente), function(f) rbindlist(lapply(c("sexo", "grupo_edad", "region", "servicio_salud", "prevision"), function(v) {
  s <- base[fuente == f]; x <- trimws(as.character(s[[v]])); na <- is.na(s[[v]]) | x %in% SIN
  data.table(fuente = f, variable = v, n = sum(s$n), sin_dato = sum(s$n[na]), pct = round(100 * sum(s$n[na]) / sum(s$n), 2)) }))))
guardar(falt, "tabla_s3_faltantes")
falt_anio <- base[, .(n = sum(n), sin_servicio = sum(n[is.na(servicio_salud) | trimws(as.character(servicio_salud)) %in% SIN]),
                      sin_edad = sum(n[is.na(grupo_edad) | trimws(as.character(grupo_edad)) %in% SIN])), by = .(fuente, anio)][order(fuente, anio)]
guardar(falt_anio, "tabla_s3_faltantes_anio")

# Tabla 3 y S2: controles contra cifras de referencia ---------------------------------------------------------
ctl <- as.data.table(jsonlite::fromJSON(file.path(RAIZ, "inst", "extdata", "controles.json")))
ctl[, diferencia := obtenido - valor]
ctl[, tipo := fifelse(modulo == "cancer_oral", "Independiente", "Análisis del autor")]
guardar(ctl[, .(modulo, fuente, metrica, subgrupo, sexo, anio_desde, anio_hasta, referencia, valor, obtenido, diferencia, tolerancia, estado, tipo)],
        "tabla_s2_controles")
guardar(ctl[, .(controles = .N, coinciden = sum(estado == "coincide")), by = .(modulo, tipo)], "tabla3_controles_modulo")

# Mortalidad 2021 (control de Ortega Ceavichay 2023): numerador y denominador ---------------------------------
c21 <- ctl[modulo == "cancer_oral" & anio_desde == 2021]
sg <- strsplit(c21$subgrupo, ";", fixed = TRUE)[[1]]
muertes <- cubo[modulo == "cancer_oral" & fuente == "defunciones_deis" & anio == 2021 & subgrupo %in% sg, sum(n)]
pob <- fread(file.path(RAIZ, "inst", "extdata", "poblacion.csv.gz"))[anio == 2021, sum(poblacion)]
guardar(data.table(muertes_2021 = muertes, poblacion_2021 = pob, tasa = 1e5 * muertes / pob, tasa_publicada = c21$valor,
                   muertes_para_tasa_publicada = round(c21$valor * pob / 1e5), poblacion_para_tasa_publicada = round(1e5 * muertes / c21$valor)),
        "mortalidad_2021")

# Trauma GRD: posición diagnóstica y RISS (casos clasificados) -------------------------------------------------
gr <- rbindlist(lapply(list.files(file.path(RAIZ, "data-casos"), "^casos_grd_20[0-9]{2}\\.csv\\.gz$", full.names = TRUE), function(f)
  fread(f, select = c("modulo", "subgrupo", "diag1", "riss"), encoding = "UTF-8", colClasses = list(character = "diag1"))))[modulo == "trauma"]
dic <- fread(file.path(RAIZ, "dictionaries", "cie10_diagnosticos.csv"), encoding = "UTF-8")[modulo == "trauma"]
cod_grd <- dic[subgrupo %in% princ("trauma", "grd"), codigo]
cod_deis <- dic[subgrupo %in% princ("trauma", "egresos_deis"), codigo]
gr[, d1 := paste0(substr(diag1, 1, 3), ".", substr(diag1, 4, 4))]
def <- gr[subgrupo %in% princ("trauma", "grd")]
pos <- data.table(definicion = c("GRD por defecto (cualquier posición)", "GRD, solo diagnóstico principal",
                                 "Definición DEIS aplicada al diagnóstico principal GRD"),
                  episodios = c(nrow(def), def[d1 %in% cod_grd, .N], gr[d1 %in% cod_deis, .N]))
pos[, pct_defecto := round(100 * episodios / nrow(def), 1)]
guardar(pos, "trauma_posicion_diagnostica")
guardar(def[, .N, by = .(banda = cut(riss, c(-1, 3, 8, 15, 24, Inf), labels = c("0-3", "4-8", "9-15", "16-24", "25+")))][order(banda)][,
        pct := round(100 * N / sum(N), 1)][], "trauma_riss")

source(file.path(RAIZ, "articulos", "procedencia.R"), encoding = "UTF-8")
registrar_corrida(OUT, raiz = RAIZ, parametros = list(script = "plataforma_diseases/analisis.R"), paquetes = c("yaml", "jsonlite"))
