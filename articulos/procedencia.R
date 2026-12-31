# Procedencia de las corridas de los artículos ------------------------------------------------------------
# Deja en la carpeta de resultados un PROCEDENCIA.json con lo necesario para saber de dónde salió cada cifra:
# commit del repositorio (y si había cambios sin guardar), versión de datos del observatorio, R y paquetes,
# semilla, réplicas bootstrap y la huella (sha256) de cada archivo de salida.
#
# Regla (ver articulos/README.md): las cifras de un manuscrito salen solo de una corrida con
# "repositorio_limpio": true, cuyo commit queda etiquetado al enviar. Una corrida desde una copia suelta
# (kit en Descargas, sesión de Claude) no sirve para el manuscrito.

semilla_serie <- function(base, etiqueta) {
  # Semilla propia para cada serie: el resultado de una serie no depende de cuáles se calcularon antes.
  h <- sum(utf8ToInt(enc2utf8(etiqueta)) * seq_along(utf8ToInt(enc2utf8(etiqueta))))
  set.seed((base + h) %% .Machine$integer.max)
}

registrar_corrida <- function(out_dir, raiz = ".", parametros = list(), paquetes = character()) {
  git <- function(...) tryCatch(suppressWarnings(system2("git", c("-C", shQuote(raiz), ...), stdout = TRUE, stderr = FALSE)),
                                error = function(e) character())
  commit <- git("rev-parse", "HEAD")
  # Cambios sin guardar fuera de la carpeta de resultados (las salidas recién escritas no cuentan).
  rel <- sub(paste0("^", normalizePath(raiz, winslash = "/"), "/"), "", normalizePath(out_dir, winslash = "/"))
  cambios <- git("status", "--porcelain", "--", ".", shQuote(paste0(":(exclude)", rel)))
  man <- file.path(raiz, "inst", "extdata", "manifest.json")
  version_datos <- if (file.exists(man)) jsonlite::fromJSON(man)$version else NA_character_
  arch <- setdiff(list.files(out_dir, full.names = TRUE, recursive = TRUE), file.path(out_dir, "PROCEDENCIA.json"))
  sha <- vapply(arch, function(f) {
    if (nzchar(Sys.which("sha256sum"))) strsplit(system2("sha256sum", shQuote(f), stdout = TRUE), " ")[[1]][1]
    else unname(tools::md5sum(f))
  }, character(1))
  pq <- unique(c("data.table", paquetes))
  info <- list(
    fecha = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    commit = if (length(commit)) commit else NA_character_,
    repositorio_limpio = length(commit) > 0 && !length(cambios),
    cambios_sin_guardar = cambios,
    version_datos = version_datos,
    r = R.version.string,
    paquetes = as.list(vapply(pq, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_),
                              character(1))),
    parametros = parametros,
    salidas = as.list(stats::setNames(sha, basename(arch)))
  )
  jsonlite::write_json(info, file.path(out_dir, "PROCEDENCIA.json"), auto_unbox = TRUE, pretty = TRUE)
  if (!info$repositorio_limpio)
    message("Aviso: el repositorio tiene cambios sin guardar (o no es un repositorio git). ",
            "Esta corrida no sirve para el manuscrito: guarda los cambios (commit) y vuelve a correr.")
  invisible(info)
}
