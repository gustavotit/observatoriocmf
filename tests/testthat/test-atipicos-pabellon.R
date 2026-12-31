# Hospital con registro atípico (GRD) y sensibilidad con pabellón (DEIS), con los datos publicados.
datos_ok <- function() nzchar(cmf_data_dir()) && !is.null(cmf_load("cubo")) && "hosp_atipico" %in% names(cmf_load("cubo"))

test_that("excluir el hospital atípico solo resta sus episodios y reproduce el artículo de patología maxilar", {
  skip_if_not(datos_ok())
  a <- cmf_query("patologia_maxilar", "grd", metric = "conteo", suppress = FALSE)
  b <- cmf_query("patologia_maxilar", "grd", metric = "conteo", excluir_atipicos = TRUE, suppress = FALSE)
  expect_true(all(b$n <= a$n))
  expect_equal(a[anio == 2024]$n - b[anio == 2024]$n, 524)   # Magallanes 2024 (Med Oral, resultados)
  expect_equal(a[anio == 2023]$n - b[anio == 2023]$n, 329)
  expect_error(cmf_query("trauma", "egresos_deis", excluir_atipicos = TRUE), "solo para GRD")
  expect_equal(cmf_query("trauma", "grd", metric = "conteo")$n, cmf_query("trauma", "grd", metric = "conteo", excluir_atipicos = FALSE)$n)
})

test_that("la sensibilidad con pabellón excluye los años sin el campo y no supera el total", {
  skip_if_not(datos_ok())
  a <- cmf_query("patologia_maxilar", metric = "conteo", suppress = FALSE)
  p <- cmf_query("patologia_maxilar", metric = "conteo", solo_pabellon = TRUE, suppress = FALSE)
  expect_false(any(c(2012, 2021:2025) %in% p$anio))
  m <- merge(a, p, by = "anio")
  expect_true(all(m$n.y <= m$n.x))
  expect_equal(attr(p, "cmf_query")$anios_sin_pabellon, c(2012L, 2021:2025))
})
