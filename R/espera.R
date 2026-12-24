# Lista de espera (Visor Ciudadano del MINSAL) -------------------------------------------------------------------
#
# Dos tablas agregadas: consultas nuevas por mes, especialidad y Servicio de Salud (le_consultas) y cirugías por
# prestación y Servicio de Salud (le_cirugias). Son existencias a fin de mes: cuántos registros siguen esperando. No
# miden cuánto esperó quien ya fue atendido, y también bajan cuando la lista se depura.

LE_CMF <- c("CIRUGÍA Y TRAUMATOLOGÍA BUCO MAXILOFACIAL", "CIRUGÍA BUCAL")
LE_ESPECIALIDADES <- list(
  "Cirugía maxilofacial y bucal" = LE_CMF,
  "Trastornos temporomandibulares y dolor orofacial" = "TRASTORNOS TEMPOROMANDIBULARES Y DOLOR OROFACIAL",
  "Patología oral" = "PATOLOGÍA ORAL")
LE_FUENTE <- "Visor Ciudadano de lista de espera (MINSAL)"
LE_MEDIDAS <- c(casos = "En espera, n", tasa = "En espera por 100.000 habitantes", promedio_dias = "Promedio de espera, días",
                mediana_dias = "Mediana de espera, días", pct_mayor_12m = "Esperan más de 12 meses, %",
                ingresos = "Ingresos del mes, n")
LE_MES_LBL <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre",
                "noviembre", "diciembre")
le_mes_lbl <- function(x) { x <- as.Date(x); paste(LE_MES_LBL[as.integer(format(x, "%m"))], "de", format(x, "%Y")) }

le_meta <- function(q, by, tipo, etiqueta, medida, detalle) {
  data.table::setattr(q, "cmf_query", list(metric = "conteo", by = by, version = cmf_version(), filtros = list(),
                                           fuente_txt = LE_FUENTE, etiqueta = etiqueta, tipo = tipo, medida = medida,
                                           detalle = detalle))
  q[]
}

# Población del año del corte; si la fuente no llega a ese año (FONASA), la del último disponible.
le_poblacion <- function(anio, denominador) {
  p <- pob_tabla(denominador)
  a <- min(anio, max(p$anio))
  list(anio = a, d = p[p$anio == a, .(poblacion = as.numeric(sum(poblacion))), by = servicio_salud])
}

#' Lista de espera de consultas nuevas de especialidad
#'
#' Suma de especialidades: los casos y los ingresos se suman, y el promedio y el porcentaje sobre 12 meses se ponderan
#' por los casos. La mediana no se puede combinar: solo se informa cuando la celda viene de una sola especialidad.
#' @param especialidad "Cirugía maxilofacial y bucal" (por defecto; el visor está pasando la cirugía bucal a
#'   maxilofacial, así que por separado la primera baja y la segunda sube), "Trastornos temporomandibulares y dolor
#'   orofacial", "Patología oral" o los nombres del visor.
#' @param servicio_salud Códigos de Servicio de Salud. NULL = total país.
#' @param by "mes" o "servicio_salud".
#' @param mes Corte ("AAAA-MM-01") para `by = "servicio_salud"`. NULL = el último.
#' @param denominador "ine" o "fonasa" para la tasa por 100.000.
#' @return data.table con casos, ingresos, tasa, promedio_dias, mediana_dias y pct_mayor_12m.
#' @export
cmf_espera_consultas <- function(especialidad = "Cirugía maxilofacial y bucal", servicio_salud = NULL,
                                 by = c("mes", "servicio_salud"), mes = NULL, denominador = c("ine", "fonasa")) {
  by <- match.arg(by); denominador <- match.arg(denominador)
  x <- cmf_load("le_consultas")
  if (is.null(x) || !nrow(x)) stop("No hay lista de espera de consultas publicada")
  esp <- unlist(lapply(especialidad, function(e) LE_ESPECIALIDADES[[e]] %||% e), use.names = FALSE)
  falta <- setdiff(esp, x$especialidad)
  if (length(falta)) stop("Especialidad desconocida: ", paste(falta, collapse = ", "))
  ss_sel <- servicio_salud; corte <- mes
  x <- data.table::copy(x)[x$especialidad %in% esp]
  x[, `:=`(mes = as.Date(mes), nacional = as.logical(nacional))]
  if (by == "servicio_salud") {
    corte <- if (length(corte)) as.Date(corte) else max(x$mes)
    x <- x[x$mes == corte & !x$nacional]
    if (length(ss_sel)) x <- x[x$servicio_salud %in% ss_sel]
  } else x <- if (length(ss_sel)) x[x$servicio_salud %in% ss_sel] else x[x$nacional]
  if (!nrow(x)) stop("Sin registros en la lista de espera para esa selección")
  q <- x[, .(filas = .N, casos = sum(casos, na.rm = TRUE), ingresos = sum(ingresos, na.rm = TRUE),
             promedio_dias = sum(promedio_dias * casos, na.rm = TRUE) / sum(casos[!is.na(promedio_dias)]),
             pct_mayor_12m = 100 * sum(prop_mayor_12m * casos, na.rm = TRUE) / sum(casos[!is.na(prop_mayor_12m)]),
             mediana_dias = if (.N == 1) as.numeric(mediana_dias) else NA_real_), by = by]
  pobl <- function(anio) {
    p <- le_poblacion(anio, denominador)$d
    if (length(ss_sel)) p[p$servicio_salud %in% ss_sel] else p
  }
  if (by == "mes") {
    a <- as.integer(format(q$mes, "%Y"))
    pa <- vapply(unique(a), function(y) sum(pobl(y)$poblacion), 0)
    q[, poblacion := pa[match(a, unique(a))]]
  } else {
    p <- pobl(as.integer(format(corte, "%Y")))
    q[, poblacion := p$poblacion[match(q$servicio_salud, p$servicio_salud)]]
    q[, mes := corte]
  }
  q[, `:=`(tasa = casos / poblacion * 1e5, filas = NULL)]
  data.table::setorderv(q, by)
  le_meta(q, by, "consultas", NULL, NULL, list(especialidad = especialidad, servicio_salud = ss_sel, denominador = denominador))
}

#' Lista de espera quirúrgica por prestación
#'
#' @param modulo Módulo del observatorio: solo las prestaciones que le corresponden según `dic_prestaciones_le`.
#' @param grupo Grupos de prestaciones (ver `cmf_load("dic_prestaciones_le")`). NULL = todos los códigos.
#' @param servicio_salud Códigos de Servicio de Salud. NULL = total país.
#' @param by "servicio_salud", "codigo", "grupo" o "mes".
#' @inheritParams cmf_espera_consultas
#' @return data.table con casos y tasa; con `by = "codigo"` y un solo territorio, también la mediana y el rango intercuartílico.
#' @export
cmf_espera_cirugias <- function(modulo = NULL, grupo = NULL, servicio_salud = NULL,
                                by = c("servicio_salud", "codigo", "grupo", "mes"), mes = NULL,
                                denominador = c("ine", "fonasa")) {
  by <- match.arg(by); denominador <- match.arg(denominador)
  x <- cmf_load("le_cirugias"); dic <- cmf_load("dic_prestaciones_le")
  if (is.null(x) || !nrow(x) || is.null(dic)) stop("No hay lista de espera quirúrgica publicada")
  mod_sel <- modulo; gr_sel <- grupo; ss_sel <- servicio_salud; corte <- mes
  if (length(mod_sel)) dic <- dic[dic$modulo %in% mod_sel]
  if (length(gr_sel)) dic <- dic[dic$grupo %in% gr_sel]
  if (!nrow(dic)) stop("Sin prestaciones de lista de espera para esa selección")
  x <- merge(x, dic[, .(codigo, glosa, grupo, confirmar)], by = "codigo")
  x[, `:=`(mes = as.Date(mes), nacional = as.logical(nacional))]
  corte <- if (length(corte)) as.Date(corte) else max(x$mes)
  if (by != "mes") x <- x[x$mes == corte]
  x <- if (length(ss_sel)) x[x$servicio_salud %in% ss_sel] else if (by == "servicio_salud") x[!x$nacional] else x[x$nacional]
  grp <- if (by == "codigo") c("codigo", "glosa", "grupo", "confirmar") else by
  una <- by == "codigo" && length(ss_sel) <= 1
  q <- x[, .(casos = sum(casos), mediana_dias = if (una) mediana_dias[1] else NA_real_,
             p25_dias = if (una) p25_dias[1] else NA_real_, p75_dias = if (una) p75_dias[1] else NA_real_), by = grp]
  if (by == "servicio_salud") {
    # Un Servicio sin filas en el corte tiene cero registros publicados.
    todos <- if (length(ss_sel)) ss_sel else cmf_service_names()$codigo_servicio_salud
    q <- merge(data.table::data.table(servicio_salud = as.integer(todos)), q, by = "servicio_salud", all.x = TRUE)
    q[is.na(casos), casos := 0]
  }
  anio_c <- if (by == "mes") max(as.integer(format(q$mes, "%Y"))) else as.integer(format(corte, "%Y"))
  p <- le_poblacion(anio_c, denominador)$d
  if (length(ss_sel)) p <- p[p$servicio_salud %in% ss_sel]
  q[, poblacion := if (by == "servicio_salud") p$poblacion[match(q$servicio_salud, p$servicio_salud)] else sum(p$poblacion)]
  q[, tasa := casos / poblacion * 1e5]
  if (by == "mes") data.table::setorder(q, mes) else data.table::setorder(q, -casos)
  le_meta(q, by, "cirugias", NULL, NULL, list(modulo = mod_sel, grupo = gr_sel, servicio_salud = ss_sel, denominador = denominador, corte = corte))
}

# Deja en `n` la medida elegida, para usar los mapas y barras del observatorio.
le_vista <- function(q, medida) {
  meta <- attr(q, "cmf_query")
  out <- data.table::copy(q)
  out[, n := get(medida)]
  meta$medida <- medida
  meta$etiqueta <- LE_MEDIDAS[[medida]]
  if (medida == "tasa" && identical(meta$detalle$denominador, "fonasa")) meta$etiqueta <- sub("habitantes", "beneficiarios FONASA", meta$etiqueta)
  data.table::setattr(out, "cmf_query", meta)
  out[!is.na(n)]
}

#' Evolución mensual de la lista de espera
#' @param q Resultado de [cmf_espera_consultas()] o [cmf_espera_cirugias()] con `by = "mes"`.
#' @param medida "casos", "tasa", "promedio_dias", "mediana_dias", "pct_mayor_12m" o "ingresos".
#' @export
cmf_plot_espera <- function(q, medida = "casos", estilo = "jama", color = NULL) {
  estilo <- norm_estilo(estilo)
  d <- le_vista(q, medida); meta <- attr(d, "cmf_query")
  col <- if (estilo == "grises") "grey30" else color %||% CMF_COLORES[1]
  ggplot2::ggplot(d, ggplot2::aes(mes, n)) +
    ggplot2::geom_line(colour = col, linewidth = 0.8) + ggplot2::geom_point(colour = col, size = 1.6) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08)),
                                labels = function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)) +
    ggplot2::scale_x_date(labels = function(x) ifelse(is.na(x), "", paste0(substr(LE_MES_LBL[as.integer(format(x, "%m"))], 1, 3), "\n", format(x, "%Y"))),
                          date_breaks = "6 months") +
    ggplot2::labs(x = NULL, y = wrap_lbl(meta$etiqueta), caption = cmf_fuente(d)) + cmf_theme(estilo = estilo)
}
