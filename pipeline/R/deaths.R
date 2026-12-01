# Defunciones DEIS: varios archivos y años incompletos -------------------------------------------------
#
# El DEIS publica un archivo oficial (DEFUNCIONES_FUENTE_DEIS_1990_{año}_CIFRAS_OFICIALES.csv) y uno preliminar que
# se actualiza cada semana (DEFUNCIONES_FUENTE_DEIS_{año}_{año}_{ddmmaaaa}.csv). Cada año se toma de un solo archivo,
# primero el oficial, y se excluye el año en curso incompleto (última defunción registrada antes del 1 de diciembre).
# Los años que vienen del archivo preliminar quedan marcados en el control de calidad y en el manifiesto.

# Preliminar: lo que diga la versión ("preliminar: true/false") o, si no lo dice, un archivo sin "OFICIAL" en el nombre.
es_preliminar <- function(v) {
  if (!is.null(v$preliminar)) return(isTRUE(v$preliminar))
  !grepl("OFICIAL", toupper(paste(v$version, basename(v$archivo %||% v$url %||% ""))))
}

# Última fecha de defunción registrada en cada año: list("2024" = "2024-12-31", ...).
cobertura_anual <- function(anio, fecha) {
  d <- data.table::data.table(anio = anio, fecha = fecha)[!is.na(anio) & !is.na(fecha)]
  if (!nrow(d)) return(list())
  x <- d[, .(ultima = as.character(max(fecha))), by = anio][order(anio)]
  stats::setNames(as.list(x$ultima), x$anio)
}

# Qué años usar de cada versión. qcs: lista de qc con version, preliminar, anios y cobertura.
plan_anios_defunciones <- function(qcs) {
  if (!length(qcs)) return(data.table::data.table())
  ord <- order(vapply(qcs, function(q) isTRUE(q$preliminar), TRUE), seq_along(qcs))
  usados <- integer(); filas <- list()
  for (q in qcs[ord]) {
    anios <- sort(unique(as.integer(unlist(q$anios))))
    for (a in anios) {
      ult <- suppressWarnings(as.Date(q$cobertura[[as.character(a)]] %||% NA_character_))
      completo <- is.na(ult) || ult >= as.Date(sprintf("%d-12-01", a))
      motivo <- if (a %in% usados) "año ya cubierto por otro archivo"
                else if (!completo) paste0("año incompleto (última defunción registrada el ", format(ult, "%d-%m-%Y"), ")")
                else ""
      usar <- !nzchar(motivo)
      if (usar) usados <- c(usados, a)
      filas[[length(filas) + 1]] <- data.table::data.table(version = q$version, anio = a, usar = usar,
                                                           preliminar = isTRUE(q$preliminar), motivo = motivo)
    }
  }
  data.table::rbindlist(filas)
}

# Aplica el plan a los resultados por versión (fase 1): filtra casos y totales y anota el control de calidad.
aplicar_plan_defunciones <- function(res) {
  plan <- plan_anios_defunciones(lapply(res, `[[`, "qc"))
  if (!nrow(plan)) return(res)
  for (i in seq_along(res)) {
    v <- res[[i]]$qc$version
    p <- plan[version == v]
    ok <- p[usar == TRUE]$anio
    if (nrow(res[[i]]$eventos)) res[[i]]$eventos <- res[[i]]$eventos[anio %in% ok]
    if (nrow(res[[i]]$totales)) {
      res[[i]]$totales <- res[[i]]$totales[anio %in% ok]
      if ("version" %in% names(res[[i]]$totales)) res[[i]]$totales[, version := NULL]
    }
    res[[i]]$qc$anios_usados <- as.list(ok)
    res[[i]]$qc$anios_preliminares <- if (isTRUE(res[[i]]$qc$preliminar)) as.list(ok) else list()
    ex <- p[usar == FALSE]
    res[[i]]$qc$anios_excluidos <- if (nrow(ex)) stats::setNames(as.list(ex$motivo), ex$anio) else list()
    for (k in seq_len(nrow(ex))) log_msg("Defunciones ", v, ": se omite ", ex$anio[k], ", ", ex$motivo[k])
  }
  res
}
