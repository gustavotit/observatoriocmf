# Funciones estadísticas del artículo de patología quirúrgica maxilar -----------------------------------
# Las usa analisis.R. Dependen de data.table, MASS, sandwich y lme4 (los dos últimos opcionales).

# Regresión segmentada log-lineal tipo Joinpoint ------------------------------------------------------
# log E[n] = log(den) + b0 + b1 t + sum_j g_j (t - tau_j)+ [+ delta * pandemia]
# - Binomial negativa (MASS::glm.nb); si no converge, Poisson.
# - Puntos de quiebre en años enteros, búsqueda exhaustiva de 0 a k_max, con min_seg años por segmento
#   (contando extremos), y selección por BIC (como la opción BIC del programa Joinpoint del NCI). Cada
#   quiebre cuenta como parámetro.
# - CPA por segmento y CPA promedio (AAPC, ponderado por años) con IC 95%. Los IC son condicionales a los
#   quiebres elegidos (Joinpoint usa por defecto un método empírico; aquí se declara como limitación).
# - Autocorrelación: Ljung-Box sobre residuos de Pearson (rezago 1). Si p < 0,05, errores estándar de
#   Newey-West (sandwich::NeweyWest, rezago 1).
# - Pandemia: indicador de nivel para los años indicados; los quiebres no pueden caer dentro de esos años.
# - B > 0: IC por bootstrap paramétrico que reestima los quiebres (recomendado para los resultados finales).
#   Simulación (150 series de 24 años, un quiebre real): cobertura por tramo 92% y 91%, AAPC 87%; con los IC
#   del modelo, 81%, 72% y 80%. Se elige 1 quiebre en el 82% y a ±1 año del real en el 78%.
joinpoint_nb <- function(d, k_max = 3, min_seg = 4, pandemia = 2020:2021, alpha = 0.05, B = 0) {
  d <- data.table::as.data.table(d)[!is.na(n) & !is.na(den) & den > 0][order(anio)]
  anios <- d$anio; N <- nrow(d)
  if (N < 2 * min_seg) k_max <- 0
  d[, t := anio - min(anio)]
  usa_pand <- length(pandemia) && any(anios %in% pandemia)
  if (usa_pand) d[, pand := as.integer(anio %in% pandemia)]
  candidatos <- anios[anios >= anios[min_seg] & anios <= anios[N - min_seg + 1] & !anios %in% pandemia]
  ajustar <- function(tau) {
    x <- data.table::copy(d)
    nm <- character()
    for (j in seq_along(tau)) { v <- paste0("h", j); x[, (v) := pmax(0, anio - tau[j])]; nm <- c(nm, v) }
    f <- stats::as.formula(paste("n ~ t", if (length(nm)) paste("+", paste(nm, collapse = " + ")),
                                 if (usa_pand) "+ pand", "+ offset(log(den))"))
    fit <- tryCatch(suppressWarnings(MASS::glm.nb(f, data = x, control = stats::glm.control(maxit = 100))),
                    error = function(e) NULL)
    nb <- !is.null(fit) && is.finite(fit$theta) && fit$theta < 1e6
    if (!nb) fit <- stats::glm(f, family = stats::poisson(), data = x)
    k <- length(coef(fit)) + length(tau) + nb
    list(fit = fit, tau = tau, x = x, nb = nb, bic = -2 * as.numeric(stats::logLik(fit)) + k * log(N))
  }
  mejor <- ajustar(numeric())
  todos <- list(data.table::data.table(k = 0L, quiebres = "", bic = mejor$bic))
  for (k in seq_len(k_max)) {
    if (length(candidatos) < k) break
    combos <- utils::combn(candidatos, k, simplify = FALSE)
    combos <- Filter(function(tau) all(diff(c(anios[1], tau, anios[N])) >= min_seg - 1), combos)
    for (tau in combos) {
      m <- ajustar(tau)
      todos[[length(todos) + 1]] <- data.table::data.table(k = k, quiebres = paste(tau, collapse = ";"), bic = m$bic)
      if (m$bic < mejor$bic) mejor <- m
    }
  }
  fit <- mejor$fit; tau <- mejor$tau
  # Autocorrelación y matriz de covarianzas
  r <- stats::residuals(fit, type = "pearson")
  lb <- stats::Box.test(r, lag = 1, type = "Ljung-Box")
  V <- stats::vcov(fit); hac <- FALSE
  if (is.finite(lb$p.value) && lb$p.value < 0.05 && requireNamespace("sandwich", quietly = TRUE)) {
    V <- tryCatch(sandwich::NeweyWest(fit, lag = 1, prewhite = FALSE), error = function(e) V); hac <- TRUE
  }
  b <- stats::coef(fit); z <- stats::qnorm(1 - alpha / 2)
  nm_h <- if (length(tau)) paste0("h", seq_along(tau)) else character()
  lims <- c(anios[1], tau, anios[N])
  segs <- data.table::rbindlist(lapply(seq_len(length(lims) - 1), function(s) {
    w <- setNames(rep(0, length(b)), names(b)); w["t"] <- 1
    if (s > 1) w[nm_h[seq_len(s - 1)]] <- 1
    est <- sum(w * b); se <- sqrt(as.numeric(t(w) %*% V %*% w))
    data.table::data.table(segmento = s, desde = lims[s], hasta = lims[s + 1],
                           cpa = 100 * (exp(est) - 1), cpa_li = 100 * (exp(est - z * se) - 1),
                           cpa_ls = 100 * (exp(est + z * se) - 1),
                           p = 2 * stats::pnorm(-abs(est / se)))
  }))
  # AAPC: promedio de pendientes ponderado por la duración de cada segmento
  wt <- diff(lims) / sum(diff(lims))
  w <- setNames(rep(0, length(b)), names(b)); w["t"] <- 1
  for (j in seq_along(nm_h)) w[nm_h[j]] <- sum(wt[(j + 1):length(wt)])
  est <- sum(w * b); se <- sqrt(as.numeric(t(w) %*% V %*% w))
  aapc <- data.table::data.table(desde = anios[1], hasta = anios[N], aapc = 100 * (exp(est) - 1),
                                 aapc_li = 100 * (exp(est - z * se) - 1), aapc_ls = 100 * (exp(est + z * se) - 1))
  ajuste <- data.table::data.table(anio = anios, n = d$n, den = d$den,
                                   ajustado = stats::fitted(fit), tasa_ajustada = stats::fitted(fit) / d$den)
  # Bootstrap paramétrico (como el método empírico de Joinpoint): se simulan series desde el modelo elegido,
  # se reestiman los quiebres con el mismo número de quiebres y se toman percentiles de CPA, AAPC y quiebres.
  if (B > 0) {
    mu <- stats::fitted(fit); th <- if (mejor$nb) fit$theta else Inf
    K <- length(tau)
    combos_k <- if (K) Filter(function(tt) all(diff(c(anios[1], tt, anios[N])) >= min_seg - 1),
                              utils::combn(candidatos, K, simplify = FALSE)) else list(numeric())
    # Matrices de diseño precalculadas y theta fijo en el estimado: cada réplica es un glm.fit por combinación
    # (mismo modelo, ~50 veces más rápido que reajustar glm.nb).
    fam <- if (is.finite(th)) MASS::negative.binomial(th) else stats::poisson()
    off <- log(d$den)
    Xs <- lapply(combos_k, function(tt) {
      X <- cbind(1, t = d$t)
      for (j in seq_along(tt)) X <- cbind(X, pmax(0, anios - tt[j]))
      if (usa_pand) X <- cbind(X, pand = d$pand)
      X
    })
    sims <- lapply(seq_len(B), function(i) {
      y <- if (is.finite(th)) MASS::rnegbin(N, mu = mu, theta = th) else stats::rpois(N, mu)
      best <- NULL
      for (c_ in seq_along(Xs)) {
        m <- tryCatch(suppressWarnings(stats::glm.fit(Xs[[c_]], y, offset = off, family = fam,
                                                      control = stats::glm.control(maxit = 50))), error = function(e) NULL)
        if (is.null(m) || !m$converged) next
        ll <- sum(stats::dnbinom(y, size = if (is.finite(th)) th else 1e12, mu = m$fitted.values, log = TRUE))
        if (is.null(best) || ll > best$ll) best <- list(ll = ll, b = m$coefficients, tt = combos_k[[c_]])
      }
      if (is.null(best)) return(NULL)
      # Pendientes finales con theta reestimado en la combinación elegida (propaga la incertidumbre de theta).
      if (is.finite(th)) {
        X <- Xs[[match(list(best$tt), combos_k)]]
        m2 <- tryCatch(suppressWarnings(MASS::glm.nb(y ~ X - 1 + offset(off), control = stats::glm.control(maxit = 50))),
                       error = function(e) NULL)
        if (!is.null(m2)) best$b <- stats::coef(m2)
      }
      sl <- cumsum(best$b[2:(K + 2)])
      lw <- diff(c(anios[1], best$tt, anios[N])) / (anios[N] - anios[1])
      c(sl, sum(lw * sl), best$tt)
    })
    sims <- do.call(rbind, Filter(Negate(is.null), sims))
    q <- function(v) 100 * (exp(stats::quantile(v, c(alpha / 2, 1 - alpha / 2), names = FALSE)) - 1)
    for (s in seq_len(K + 1)) { ci <- q(sims[, s]); segs[s, `:=`(cpa_li = ci[1], cpa_ls = ci[2])] }
    ci <- q(sims[, K + 2]); aapc[, `:=`(aapc_li = ci[1], aapc_ls = ci[2])]
    if (K) {
      qb <- apply(sims[, (K + 3):(2 * K + 2), drop = FALSE], 2, stats::quantile, c(alpha / 2, 1 - alpha / 2), names = FALSE)
      segs[, quiebre_ic := c(paste0(qb[1, ], "-", qb[2, ]), NA_character_)]
    }
    segs[, p := NA_real_]
  }
  list(segmentos = segs, aapc = aapc, quiebres = tau, n_quiebres = length(tau), bic = mejor$bic,
       ic = if (B > 0) paste0("bootstrap paramétrico (", nrow(sims), " réplicas)") else if (hac) "Newey-West" else "modelo",
       modelo = if (mejor$nb) "Binomial negativa" else "Poisson", theta = if (mejor$nb) fit$theta else NA_real_,
       rr_pandemia = if (usa_pand) exp(b[["pand"]]) else NA_real_,
       ljung_box_p = lb$p.value, newey_west = hac, ajuste = ajuste, candidatos = data.table::rbindlist(todos))
}

# Resumen en una tabla (una fila por segmento, con la AAPC repetida)
joinpoint_tabla <- function(jp, serie) {
  s <- data.table::copy(jp$segmentos)
  s[, `:=`(serie = serie, ic = jp$ic, modelo = jp$modelo, n_quiebres = jp$n_quiebres, aapc = jp$aapc$aapc,
           aapc_li = jp$aapc$aapc_li, aapc_ls = jp$aapc$aapc_ls, rr_pandemia = jp$rr_pandemia,
           ljung_box_p = jp$ljung_box_p, newey_west = jp$newey_west)]
  data.table::setcolorder(s, "serie")
  s
}

# Variación entre áreas (Servicios de Salud) ----------------------------------------------------------
# Estandarización indirecta por edad quinquenal y sexo: esperados E_i = sum_e tasa_nacional_e * pob_ie,
# con la tasa nacional calculada sobre los casos con área conocida (así sum O = sum E).
# Devuelve O, E, razón estandarizada (RE = O/E) con IC exacto de Poisson y límites del funnel plot.
small_area <- function(casos, pob, area = "servicio_salud", estratos = c("grupo_edad_5", "sexo")) {
  casos <- data.table::as.data.table(casos)[!is.na(get(area)) & stats::complete.cases(casos[, estratos, with = FALSE])]
  pob <- data.table::as.data.table(pob)[!is.na(get(area))]
  pob <- pob[, .(pob = sum(poblacion)), by = c(area, estratos)]
  nac <- merge(casos[, .(o = sum(n)), by = estratos], pob[, .(p = sum(pob)), by = estratos], by = estratos, all.y = TRUE)
  nac[is.na(o), o := 0]; nac[, tasa := o / p]
  e <- merge(pob, nac[, c(estratos, "tasa"), with = FALSE], by = estratos)[, .(E = sum(tasa * pob), pob = sum(pob)), by = area]
  o <- casos[, .(O = sum(n)), by = area]
  x <- merge(e, o, by = area, all.x = TRUE); x[is.na(O), O := 0]
  x[, `:=`(re = O / E, re_li = stats::qchisq(0.025, 2 * O) / 2 / E, re_ls = stats::qchisq(0.975, 2 * (O + 1)) / 2 / E)]
  x[O == 0, re_li := 0]
  for (p in c(0.025, 0.975, 0.001, 0.999)) x[, (paste0("lim_", p)) := stats::qpois(p, E) / E]
  x[, fuera := data.table::fifelse(re > lim_0.999 | re < lim_0.001, "Fuera 99,8%",
                                   data.table::fifelse(re > lim_0.975 | re < lim_0.025, "Fuera 95%", "Dentro"))]
  x[]
}

# Estadísticos clásicos de variación de áreas pequeñas (McPherson et al., 1982):
# razón extrema (máx/mín RE entre áreas con al menos `e_min` esperados), coeficiente de variación ponderado
# y componente sistemático de variación (SCV x 100), que descuenta la variación aleatoria de Poisson.
variacion_areas <- function(sa, e_min = 10) {
  s <- sa[E >= e_min]
  k <- nrow(s)
  scv <- 100 * (sum(((s$O - s$E) / s$E)^2) - sum(1 / s$E)) / k
  # La razón extrema no está definida si un área tiene 0 casos: se calcula entre áreas con casos, se informa cuántas
  # quedan fuera, y se agrega P90/P10, que no depende de los extremos.
  pos <- s[O > 0]
  q <- function(p) stats::quantile(s$re, p, names = FALSE)
  data.table::data.table(areas = k, egresos = sum(s$O), areas_sin_casos = k - nrow(pos),
                         razon_extrema = if (nrow(pos) >= 2) max(pos$re) / min(pos$re) else NA_real_,
                         p90_p10 = if (q(0.10) > 0) q(0.90) / q(0.10) else NA_real_,
                         p75_p25 = if (q(0.25) > 0) q(0.75) / q(0.25) else NA_real_,
                         cv_ponderado = stats::sd(s$re) / stats::weighted.mean(s$re, s$E), scv_x100 = scv)
}

funnel_plot <- function(sa, etiqueta = "nombre", titulo_x = "Egresos esperados", pal = c("#374E55", "#DF8F44", "#B24745")) {
  e <- seq(max(1, min(sa$E) * 0.8), max(sa$E) * 1.05, length.out = 300)
  lim <- data.table::rbindlist(lapply(list(c(0.025, 0.975, "95%"), c(0.001, 0.999, "99,8%")), function(p) {
    data.table::data.table(E = e, lo = stats::qpois(as.numeric(p[1]), e) / e, hi = stats::qpois(as.numeric(p[2]), e) / e, nivel = p[3])
  }))
  lim[lo <= 0, lo := NA_real_]                     # escala log: el límite inferior 0 no se dibuja
  sa <- data.table::copy(sa)[, re_plot := pmax(re, 0.01)]
  data.table::set(sa, j = etiqueta, value = sub("^Metropolitano ", "SSM ", sa[[etiqueta]]))
  ggplot2::ggplot(sa, ggplot2::aes(E, re_plot)) +
    ggplot2::geom_hline(yintercept = 1, linewidth = 0.3) +
    ggplot2::geom_line(data = lim, ggplot2::aes(E, lo, linetype = nivel), linewidth = 0.3, colour = "grey40") +
    ggplot2::geom_line(data = lim, ggplot2::aes(E, hi, linetype = nivel), linewidth = 0.3, colour = "grey40") +
    ggplot2::geom_point(ggplot2::aes(colour = fuera), size = 1.6) +
    ggplot2::geom_text(data = sa[fuera == "Fuera 99,8%"], ggplot2::aes(label = get(etiqueta)), size = 2.3,
                       hjust = -0.12, vjust = 0.5, check_overlap = TRUE) +
    ggplot2::scale_y_log10() +
    ggplot2::scale_colour_manual(values = c(Dentro = pal[1], "Fuera 95%" = pal[2], "Fuera 99,8%" = pal[3]), drop = FALSE) +
    ggplot2::scale_linetype_manual(values = c("95%" = "dashed", "99,8%" = "dotted")) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.22))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = titulo_x, y = "Observados / esperados (log)", colour = NULL, linetype = NULL)
}

# Logístico mixto: CMA vs hospitalización con intercepto aleatorio por hospital ------------------------
# MOR (odds ratio mediano, Merlo et al. 2006) = exp(sqrt(2 * sigma2) * qnorm(0.75)): la mediana del OR entre
# dos hospitales al azar para un mismo paciente. ICC latente = sigma2 / (sigma2 + pi^2/3).
mor_cma <- function(cs, formula_fija = "subgrupo + grupo_edad + sexo + fonasa + factor(anio)") {
  if (!requireNamespace("lme4", quietly = TRUE)) return(NULL)
  x <- data.table::as.data.table(cs)[!is.na(cod_hospital) & actividad %in% c("CMA", "Hospitalización")]
  x[, `:=`(cma = as.integer(actividad == "CMA"), fonasa = as.integer(prevision %in% "FONASA"),
           cod_hospital = factor(cod_hospital))]
  x <- x[stats::complete.cases(x[, .(grupo_edad, sexo)])]
  # Grupo de referencia: el más frecuente (estimaciones estables)
  for (k in c("subgrupo", "grupo_edad", "sexo")) {
    lv <- names(sort(table(x[[k]]), decreasing = TRUE)); data.table::set(x, j = k, value = factor(x[[k]], levels = lv))
  }
  if (length(unique(x$anio)) < 2) formula_fija <- sub("\\s*\\+\\s*factor\\(anio\\)", "", formula_fija)
  f1 <- stats::as.formula(paste("cma ~", formula_fija, "+ (1 | cod_hospital)"))
  fit <- lme4::glmer(f1, data = x, family = stats::binomial(), nAGQ = 1,
                     control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  fit0 <- stats::glm(stats::as.formula(paste("cma ~", formula_fija)), data = x, family = stats::binomial())
  s2 <- as.numeric(lme4::VarCorr(fit)$cod_hospital)
  lrt <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0)))
  # Antes del perfil: confint(method = "profile") altera el modelo y encogería estos efectos (lme4).
  re <- lme4::ranef(fit, condVar = TRUE)$cod_hospital
  pv <- attr(re, "postVar")
  hosp <- data.table::data.table(cod_hospital = rownames(re), efecto = re[, 1], se = sqrt(pv[1, 1, ]))
  # IC del MOR por perfil del parámetro de varianza (si falla, solo puntual)
  ci <- tryCatch(suppressWarnings(stats::confint(fit, parm = "theta_", method = "profile", oldNames = FALSE)),
                 error = function(e) matrix(NA_real_, 1, 2))
  mor <- function(sd) exp(sqrt(2) * sd * stats::qnorm(0.75))
  b <- lme4::fixef(fit); se <- sqrt(diag(as.matrix(stats::vcov(fit))))
  or <- data.table::data.table(termino = names(b), or = exp(b), or_li = exp(b - 1.96 * se), or_ls = exp(b + 1.96 * se),
                               p = 2 * stats::pnorm(-abs(b / se)))[termino != "(Intercept)" & !grepl("^factor\\(anio\\)", termino)]
  hosp <- merge(hosp, x[, .(n = .N, pct_cma = 100 * mean(cma)), by = cod_hospital], by = "cod_hospital")
  list(or = or, sigma2 = s2, mor = mor(sqrt(s2)), mor_li = mor(ci[1, 1]), mor_ls = mor(ci[1, 2]),
       icc = s2 / (s2 + pi^2 / 3), lrt = lrt, lrt_p = 0.5 * stats::pchisq(lrt, 1, lower.tail = FALSE),
       n = nrow(x), hospitales = length(unique(x$cod_hospital)), hospital = hosp[order(efecto)])
}
