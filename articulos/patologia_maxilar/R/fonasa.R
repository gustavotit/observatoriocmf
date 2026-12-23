#!/usr/bin/env Rscript
# Población FONASA para los denominadores de GRD ------------------------------------------------------------
#
# GRD es la red pública: la población en riesgo son los beneficiarios FONASA, no toda la población. Con la
# población INE, las áreas con mucha ISAPRE (p. ej. los Servicios Metropolitanos Oriente y Central) aparecen
# con tasas bajas por la mezcla de seguros y no por menor actividad.
#
# Uso:  Rscript R/fonasa.R [carpeta]      (por defecto datos/fonasa_raw/; lo llama EJECUTAR.py)
#
# Entrada: los archivos de la base de beneficiarios de FONASA (datos abiertos), como se descargan:
#   .csv / .txt (cualquier separador y codificación), .zip con esos archivos dentro, o .xlsx.
#   Columnas según el diccionario de FONASA: Mes Informacion, Sexo, Edad Tramo, Región Beneficiario,
#   Comuna Beneficiario (las demás se ignoran). Sirven los microdatos (una fila por beneficiario) y también una
#   tabla ya agregada con una columna de conteo (Cantidad, Beneficiarios, Total, N...).
#   Basta UN MES POR AÑO: si hay varios, se usa el más cercano a junio (fecha de referencia de las proyecciones
#   INE). Para no descargar de más: junio de 2019 a 2025.
#
# Salida: datos/poblacion_fonasa.csv.gz con el mismo esquema que la población INE del observatorio
#   (anio, region, servicio_salud, sexo, edad_min, edad_max, grupo_edad_5, poblacion) y
#   datos/poblacion_fonasa_reporte.csv (mes usado, total, % sin comuna/sexo/edad, razón FONASA/INE por año).

suppressPackageStartupMessages(library(data.table))
LECTOR_VERSION <- "3"   # súbelo si cambia la lectura: EJECUTAR.py rehace la población
KIT <- normalizePath(".")
args <- commandArgs(trailingOnly = TRUE)
RAW <- if (length(args)) args[1] else file.path(KIT, "datos", "fonasa_raw")
if (!dir.exists(RAW)) stop("No existe la carpeta ", RAW, ": pon ahí los archivos de beneficiarios FONASA")
OBS <- file.path(KIT, "datos", "observatorio")

norm <- function(x) {
  x <- iconv(enc2utf8(as.character(x)), "UTF-8", "ASCII//TRANSLIT", sub = "")
  gsub("[^A-Z0-9]", "", toupper(x))
}
norm_nombre <- function(x) gsub("[^A-Z]", "", norm(x))

# Archivos ------------------------------------------------------------------------------------------------------
tmp <- file.path(tempdir(), "fonasa_raw"); dir.create(tmp, showWarnings = FALSE)
archivos <- list.files(RAW, recursive = TRUE, full.names = TRUE, pattern = "\\.(csv|txt|zip|xlsx|xls)$", ignore.case = TRUE)
zips <- archivos[grepl("\\.zip$", archivos, ignore.case = TRUE)]
for (z in zips) archivos <- c(archivos, file.path(tmp, utils::unzip(z, exdir = tmp, junkpaths = TRUE) |> basename()))
archivos <- unique(archivos[!grepl("\\.zip$", archivos, ignore.case = TRUE)])
archivos <- archivos[!grepl("diccionario|^leeme|^readme", basename(archivos), ignore.case = TRUE)]
if (!length(archivos)) stop("No hay archivos .csv/.txt/.zip/.xlsx en ", RAW)

# Columnas por nombre normalizado
ROL <- list(mes = c("MESINFORMACION", "MESINFORMACIN", "MES", "PERIODO", "PERIODOINFORMACION", "FECHA"),
            sexo = c("SEXO", "SEXOBENEFICIARIO"),
            edad = c("EDADTRAMO", "TRAMOEDAD", "EDAD", "GRUPOEDAD", "EDADBENEFICIARIO"),
            region = c("REGIONBENEFICIARIO", "REGION", "CODIGOREGION"),
            comuna = c("COMUNABENEFICIARIO", "COMUNA", "CODIGOCOMUNA", "NOMBRECOMUNA"),
            n = c("CANTIDAD", "BENEFICIARIOS", "NBENEFICIARIOS", "TOTAL", "N", "CONTEO", "NUMERO", "NUMEROBENEFICIARIOS"))
detecta <- function(nm) {
  k <- norm(nm)
  out <- lapply(ROL, function(c) { i <- match(c, k); i <- i[!is.na(i)]; if (length(i)) nm[i[1]] else NA_character_ })
  # Respaldo: columnas que CONTIENEN la palabra (p. ej. MES_INFORMACION_AAAAMM, GLS_COMUNA, REGION_COR,
  # CANTIDAD_BENEFICIARIOS). Para comuna/región se prefiere el código si existe.
  clave <- list(mes = "^MES|PERIODO", edad = "EDAD", sexo = "SEXO", comuna = "COMUNA", region = "REGION",
                n = "CANTIDAD|NUMERO|^TOTAL|^NBENEF")
  for (r in names(clave)) if (is.na(out[[r]])) {
    i <- grep(clave[[r]], k)
    if (r %in% c("comuna", "region") && length(i) > 1) i <- i[order(!grepl("COD|CUT|ID", k[i]))]
    if (length(i)) out[[r]] <- nm[i[1]]
  }
  out
}

lee <- function(f) {
  if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
    hojas <- readxl::excel_sheets(f)
    x <- rbindlist(lapply(hojas, function(h) as.data.table(readxl::read_excel(f, sheet = h, col_types = "text"))), fill = TRUE)
  } else {
    # Codificación: UTF-8 salvo que los nombres de columna no sean UTF-8 válido (archivos en Latin-1).
    # Se mira el encabezado y las primeras líneas de datos (el encabezado puede ser ASCII y los datos Latin-1).
    muestra <- readLines(f, n = 5000, warn = FALSE)
    enc <- if (all(validUTF8(muestra)) && !any(grepl("\u00c3[\u0080-\u00bf]", muestra))) "UTF-8" else "Latin-1"
    h <- fread(f, nrows = 0, encoding = enc)
    cols <- detecta(names(h))
    sel <- unique(stats::na.omit(unlist(cols)))
    x <- fread(f, select = sel, colClasses = "character", encoding = enc, showProgress = FALSE)
  }
  for (j in names(x)) if (is.character(x[[j]]) && !all(validUTF8(x[[j]]))) set(x, j = j, value = iconv(x[[j]], "latin1", "UTF-8"))
  todas <- if (exists("h", inherits = FALSE)) names(h) else names(x)
  cols <- detecta(names(x))
  message("  ", basename(f), " -> ", paste(sprintf("%s=%s", names(cols), ifelse(is.na(unlist(cols)), "\u2014", unlist(cols))), collapse = ", "),
          "\n     columnas del archivo: ", paste(todas, collapse = ", "))
  falta <- setdiff(c("sexo", "edad"), names(cols)[!is.na(unlist(cols))])
  if (length(falta)) stop(basename(f), ": no encuentro columnas de ", paste(falta, collapse = ", "),
                          ". Columnas del archivo: ", paste(todas, collapse = ", "))
  if (is.na(cols$comuna)) message("     \u26a0 sin comuna", if (is.na(cols$region)) " ni región" else "",
                                  ": ese año se reparte entre Servicios según la estructura INE (", if (is.na(cols$region)) "nacional" else "dentro de cada región", ")")
  y <- data.table(mes = if (!is.na(cols$mes)) x[[cols$mes]] else basename(f),
                  sexo = x[[cols$sexo]], edad = x[[cols$edad]],
                  region = if (!is.na(cols$region)) x[[cols$region]] else NA_character_,
                  comuna = if (!is.na(cols$comuna)) x[[cols$comuna]] else NA_character_,
                  n = if (!is.na(cols$n)) suppressWarnings(as.numeric(gsub("[^0-9.]", "", x[[cols$n]]))) else 1)
  # Se agrega de inmediato: los microdatos mensuales tienen del orden de 17 millones de filas.
  y <- y[, .(n = sum(n, na.rm = TRUE)), by = .(mes, sexo, edad, region, comuna)]
  y[is.na(mes) | !nzchar(mes), mes := basename(f)]
  y[, archivo := basename(f)]
  message("  ", basename(f), ": ", format(sum(y$n), big.mark = ".", decimal.mark = ","), " beneficiarios")
  y
}
message("Leyendo ", length(archivos), " archivo(s) de ", RAW)
b <- rbindlist(lapply(archivos, lee), fill = TRUE)

# Año y mes: AAAAMM, AAAA-MM(-DD), MM-AAAA, o el nombre del archivo
ym <- function(s) {
  s <- as.character(s)
  a <- vapply(seq_along(s), function(i) { m <- regmatches(s[i], regexpr("(19|20)[0-9]{2}", s[i])); if (length(m)) as.integer(m) else NA_integer_ }, 1L)
  resto <- sub("(19|20)[0-9]{2}", "", s)
  m <- suppressWarnings(as.integer(sub("^\\D*(\\d{1,2}).*$", "\\1", resto)))
  m[is.na(m) | m < 1 | m > 12] <- NA_integer_
  list(anio = a, mes = m)
}
u <- unique(b[, .(mes, archivo)])
p <- ym(u$mes); u[, `:=`(anio = p$anio, m = p$mes)]
sin_anio <- is.na(u$anio)
if (any(sin_anio)) { p2 <- ym(u$archivo[sin_anio]); u[sin_anio, `:=`(anio = p2$anio, m = p2$mes)] }
b <- merge(b, u, by = c("mes", "archivo"))
if (anyNA(b$anio)) stop("No pude leer el año de: ", paste(unique(b[is.na(anio)]$archivo), collapse = ", "))
b[is.na(m), m := 6L]
elegido <- unique(b[, .(anio, m)])[, .SD[which.min(abs(m - 6))], by = anio]
b <- merge(b, elegido, by = c("anio", "m"))

# Sexo, edad y comuna ---------------------------------------------------------------------------------------------
s <- norm(b$sexo)
b[, sexo := fifelse(startsWith(s, "H") | startsWith(s, "MASC") | s == "1", "Hombre",
                    fifelse(startsWith(s, "MUJ") | startsWith(s, "F") | s == "2", "Mujer", NA_character_))]
# Edad: cualquier tramo ("20 a 24 años", "De 0 a 9", "Menor de 1 año", "80 y más", edad exacta). Se guarda el tramo
# [lo, hi] y después se lleva a grupos quinquenales: un tramo de 5 años pasa directo; uno más ancho (p. ej. 10 años)
# se reparte entre los quinquenios que cubre según la población INE del mismo año, área y sexo.
parse_tramo <- function(e) {
  u <- unique(e); up <- toupper(iconv(enc2utf8(as.character(u)), "UTF-8", "ASCII//TRANSLIT", sub = ""))
  nums <- regmatches(up, gregexpr("[0-9]+", up))
  lo <- hi <- rep(NA_integer_, length(u))
  for (i in seq_along(u)) {
    v <- suppressWarnings(as.integer(nums[[i]])); v <- v[!is.na(v)]
    if (!length(v)) next
    if (length(v) >= 2) { lo[i] <- min(v[1:2]); hi[i] <- max(v[1:2]) }
    else if (grepl("MENOR|MENOS|BAJO|<", up[i])) { lo[i] <- 0L; hi[i] <- max(v - 1L, 0L) }
    else if (grepl("HASTA", up[i])) { lo[i] <- 0L; hi[i] <- v }
    else if (grepl("MAYOR|MAS|SOBRE|\\+|>", up[i])) { lo[i] <- v; hi[i] <- 150L }
    else { lo[i] <- v; hi[i] <- v }
  }
  data.table(edad = u, lo = lo, hi = hi)
}
tramos <- parse_tramo(b$edad)
b <- merge(b, tramos, by = "edad", all.x = TRUE)
for (a in sort(unique(b$anio))) {
  t_a <- unique(b[anio == a & !is.na(lo), .(edad, lo, hi)])[order(lo)]
  message("  Tramos de edad ", a, " (", nrow(t_a), "): ", paste(head(t_a$edad, 30), collapse = " | "),
          if (nrow(t_a) > 30) " | ..." else "", "  -> anchos: ", paste(sort(unique(pmin(t_a$hi, 150L) - t_a$lo + 1L)), collapse = ", "))
  if (nrow(t_a) && nrow(t_a) <= 25 && all(t_a$lo == t_a$hi) && max(t_a$lo) <= 25)
    stop("La edad de ", a, " parece un código de tramo (", paste(t_a$edad, collapse = ", "), "), no años: revisa el diccionario de ese archivo")
}

com <- fread(file.path(OBS, "dic_comunas.csv.gz"), colClasses = "character", encoding = "UTF-8")
com[, clave := norm_nombre(nombre_comuna)]
ALIAS <- c(COYHAIQUE = "COIHAIQUE", AYSEN = "AISEN", AISENDELGENERALCARLOSIBANEZDELCAMPO = "AISEN", LACALERA = "CALERA",
           LLAYLLAY = "LLAILLAY", PAIHUANO = "PAIGUANO", TREHUACO = "TREGUACO", PUERTONATALES = "NATALES",
           CABODEHORNOSEXNAVARINO = "CABODEHORNOS", ANTARTICACHILENA = "ANTARTICA", MARCHIGUE = "MARCHIHUE",
           OLLAGUE = "OLLAGUE", TILTIL = "TILTIL", ALHUE = "ALHUE", RANQUIL = "RANQUIL", SANJAVIERDELONCOMILLA = "SANJAVIER",
           NAVARINO = "CABODEHORNOS", ISLADEPASCUARAPANUI = "ISLADEPASCUA", RAPANUI = "ISLADEPASCUA")
cc <- unique(b$comuna)
cod <- gsub("\\D", "", cc)
es_cod <- nchar(cod) >= 4 & nchar(cod) <= 5 & !grepl("[A-Za-z]", cc)
k <- norm_nombre(cc); k <- ifelse(k %in% names(ALIAS), ALIAS[k], k)
mapa <- data.table(comuna = cc,
                   codigo_comuna = fifelse(es_cod, com$codigo_comuna[match(sprintf("%05d", as.integer(cod)), com$codigo_comuna)],
                                           com$codigo_comuna[match(k, com$clave)]))
b <- merge(b, mapa, by = "comuna", all.x = TRUE)
b <- merge(b, com[, .(codigo_comuna, region_c = as.integer(region), servicio_salud = as.integer(codigo_servicio_salud))],
           by = "codigo_comuna", all.x = TRUE)
# Región desde el archivo: número, número romano o nombre ("Región de Tarapacá", "Metropolitana", "Ñuble"...).
region_num <- function(r) {
  r0 <- unique(r); k <- norm_nombre(r0); d <- suppressWarnings(as.integer(gsub("\\D", "", r0)))
  ROM <- c(I = 1, II = 2, III = 3, IV = 4, V = 5, VI = 6, VII = 7, VIII = 8, IX = 9, X = 10, XI = 11, XII = 12,
           XIII = 13, RM = 13, XIV = 14, XV = 15, XVI = 16)
  NOM <- c(ARICA = 15, TARAPACA = 1, ANTOFAGASTA = 2, ATACAMA = 3, COQUIMBO = 4, VALPARAISO = 5, METROPOLITANA = 13,
           SANTIAGO = 13, OHIGGINS = 6, LIBERTADOR = 6, MAULE = 7, NUBLE = 16, BIOBIO = 8, ARAUCANIA = 9, LOSRIOS = 14,
           LOSLAGOS = 10, AYSEN = 11, AISEN = 11, MAGALLANES = 12)
  rom <- sub("^REGION(DE|DEL)?", "", k)
  v <- fifelse(!is.na(d) & d >= 1 & d <= 16, d, as.integer(ROM[rom]))
  for (j in names(NOM)) v[is.na(v) & grepl(j, k)] <- as.integer(NOM[[j]])
  v[match(r, r0)]
}
b[, region := fifelse(!is.na(region_c), region_c, region_num(region))]

# Reporte de calidad y salida --------------------------------------------------------------------------------------
sin_com <- unique(b[is.na(codigo_comuna) & !is.na(comuna), .(n = sum(n)), by = comuna][order(-n)])
if (nrow(sin_com)) message("Comunas sin correspondencia (se reparten entre Servicios según población INE, dentro de su región si se conoce): ",
                           paste(head(sprintf("%s (%s)", sin_com$comuna, format(sin_com$n, big.mark = ".", decimal.mark = ",")), 12), collapse = "; "))
ine <- fread(file.path(OBS, "poblacion.csv.gz"), encoding = "UTF-8")[, .(ine = sum(poblacion)), by = anio]
rep <- b[, .(mes_usado = m[1], beneficiarios = sum(n),
             pct_sin_comuna = 100 * sum(n[is.na(servicio_salud)]) / sum(n),
             pct_sin_region = 100 * sum(n[is.na(servicio_salud) & is.na(region)]) / sum(n),
             pct_sin_sexo = 100 * sum(n[is.na(sexo)]) / sum(n),
             pct_sin_edad = 100 * sum(n[is.na(lo)]) / sum(n)), by = anio]
rep <- merge(rep, ine, by = "anio", all.x = TRUE)[, razon_fonasa_ine := round(beneficiarios / ine, 3)]
rep[, nivel_geografico := fifelse(pct_sin_comuna < 5, "comuna", fifelse(pct_sin_region < 5, "region (Servicios con estructura INE)",
                                                                         "pais (Servicios con estructura INE)"))]
fwrite(rep, file.path(KIT, "datos", "poblacion_fonasa_reporte.csv"))
print(rep[, .(anio, mes_usado, beneficiarios, razon_fonasa_ine, nivel_geografico, pct_sin_comuna = round(pct_sin_comuna, 2),
              pct_sin_sexo = round(pct_sin_sexo, 2), pct_sin_edad = round(pct_sin_edad, 2))])
if (any(rep$razon_fonasa_ine < 0.5 | rep$razon_fonasa_ine > 1.05, na.rm = TRUE))
  warning("La razón FONASA/INE está fuera de 0,5-1,05 en algún año (esperable ~0,75-0,85): revisa si falta parte de la base")

# Los beneficiarios sin sexo o edad se reparten según la distribución de su comuna (conservan el total del área).
ine_g <- fread(file.path(OBS, "poblacion.csv.gz"), encoding = "UTF-8")[, g := pmin(edad_min %/% 5L * 5L, 80L)][
  , .(p = sum(poblacion)), by = .(anio, region, servicio_salud, sexo, g)]
G <- data.table(g = seq(0L, 80L, 5L))[, g_hi := fifelse(g == 80L, 150L, g + 4L)]
split_edad <- function(x) {
  x <- data.table::copy(x)[, banda := .I]
  y <- data.table::CJ(banda = x$banda, g = G$g)
  y <- merge(merge(y, G, by = "g"), x, by = "banda")
  y[, ov := pmax(0L, pmin(hi, g_hi) - pmax(lo, g) + 1L)]
  y <- y[ov > 0][, frac := fifelse(g == 80L, 1, ov / 5)]
  ss <- ine_g[, .(p_ss = sum(p)), by = .(anio, servicio_salud, sexo, g)]
  rg <- ine_g[, .(p_rg = sum(p)), by = .(anio, region, sexo, g)]
  pa <- ine_g[, .(p_pa = sum(p)), by = .(anio, sexo, g)]
  y <- merge(y, ss, by = c("anio", "servicio_salud", "sexo", "g"), all.x = TRUE)
  y <- merge(y, rg, by = c("anio", "region", "sexo", "g"), all.x = TRUE)
  y <- merge(y, pa, by = c("anio", "sexo", "g"), all.x = TRUE)
  y[, p := fifelse(!is.na(servicio_salud), p_ss, fifelse(!is.na(region), p_rg, p_pa))]
  y[is.na(p), p := fcoalesce(p_pa, 0)]
  y[, w := frac * p][, sw := sum(w), by = banda]
  y[sw <= 0, w := frac][, sw := sum(w), by = banda]
  y[, .(poblacion = sum(n * w / sw)), by = .(anio, region, servicio_salud, sexo, g)]
}
ok <- b[!is.na(sexo) & !is.na(lo), .(n = sum(n)), by = .(anio, region, servicio_salud, sexo, lo, hi)]
out <- split_edad(ok)
out[, `:=`(edad_min = g, edad_max = fifelse(g == 80L, 150L, g + 4L),
           grupo_edad_5 = fifelse(g == 80L, "80+", paste0(g, "-", g + 4L)))][, g := NULL]
tot <- b[, .(t = sum(n)), by = .(anio, region, servicio_salud)]
out <- merge(out, out[, .(v = sum(poblacion)), by = .(anio, region, servicio_salud)], by = c("anio", "region", "servicio_salud"))
out <- merge(out, tot, by = c("anio", "region", "servicio_salud"))
out[, poblacion := poblacion * t / v][, c("t", "v") := NULL]          # sin redondear: conserva el total exacto

# Beneficiarios sin Servicio (año sin comuna o comuna sin correspondencia): se reparten entre los Servicios de su
# región (o del país, si tampoco hay región) según la población INE del mismo año, sexo y tramo de edad. Conserva
# los totales FONASA nacionales y regionales; solo la distribución dentro de la región viene de INE.
ine5 <- fread(file.path(OBS, "poblacion.csv.gz"), encoding = "UTF-8")[, .(p = sum(poblacion)), by = .(anio, region, servicio_salud, sexo, grupo_edad_5)]
con_ss <- out[!is.na(servicio_salud)]
reg_ok <- out[is.na(servicio_salud) & !is.na(region)]
pais <- out[is.na(servicio_salud) & is.na(region)]
reparte <- function(x, por) {
  if (!nrow(x)) return(NULL)
  sh <- ine5[anio %in% unique(x$anio)][, w := p / sum(p), by = por]
  y <- merge(x[, c(por, "edad_min", "edad_max", "poblacion"), with = FALSE],
             sh[, c(por, setdiff(c("region", "servicio_salud"), por), "w"), with = FALSE], by = por, allow.cartesian = TRUE)
  y[, .(poblacion = sum(poblacion * w)), by = .(anio, region, servicio_salud, sexo, edad_min, edad_max, grupo_edad_5)]
}
out <- rbind(con_ss, reparte(reg_ok, c("anio", "region", "sexo", "grupo_edad_5")), reparte(pais, c("anio", "sexo", "grupo_edad_5")), use.names = TRUE)
out <- out[, .(poblacion = sum(poblacion)), by = .(anio, region, servicio_salud, sexo, edad_min, edad_max, grupo_edad_5)]
setorder(out, anio, region, servicio_salud, sexo, edad_min)
# Control: estructura por edad FONASA vs INE por año. Un quinquenio vacío o duplicado delata un tramo mal leído.
ce <- merge(out[, .(f = sum(poblacion)), by = .(anio, edad_min)][, f := f / sum(f), by = anio],
            ine_g[, .(i = as.numeric(sum(p))), by = .(anio, edad_min = g)][, i := i / sum(i), by = anio], by = c("anio", "edad_min"))
dev <- ce[i > 0.01, .(edad_razon_min = round(min(f / i), 2), edad_razon_max = round(max(f / i), 2)), by = anio]
rep <- merge(rep, dev, by = "anio", all.x = TRUE)[, version_lector := LECTOR_VERSION]
fwrite(rep, file.path(KIT, "datos", "poblacion_fonasa_reporte.csv"))
message("Estructura por edad FONASA/INE (razón de proporciones por quinquenio, mín-máx): ",
        paste(dev[, sprintf("%d %s-%s", anio, edad_razon_min, edad_razon_max)], collapse = "; "))
if (any(dev$edad_razon_min < 0.4 | dev$edad_razon_max > 2.5)) warning("La estructura por edad de algún año se aleja mucho de INE: revisa los tramos de edad")
fwrite(out, file.path(KIT, "datos", "poblacion_fonasa.csv.gz"))
message("✓ datos/poblacion_fonasa.csv.gz: años ", paste(range(out$anio), collapse = "-"), ", ",
        format(round(sum(out$poblacion)), big.mark = ".", decimal.mark = ","), " beneficiario-año")
