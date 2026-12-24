# Opciones de GRD (beneficiarios FONASA, panel fijo) y lista de espera, con los datos publicados.
datos_ok <- function() nzchar(cmf_data_dir()) && !is.null(cmf_load("le_consultas")) && !is.null(cmf_load("poblacion_fonasa"))

test_that("las opciones de GRD no cambian lo predeterminado y el denominador FONASA reproduce el artículo", {
  skip_if_not(datos_ok())
  a <- cmf_query("patologia_maxilar", "grd", metric = "ajustada")
  b <- cmf_query("patologia_maxilar", "grd", metric = "ajustada", denominador = "fonasa")
  expect_equal(a$n, b$n)
  expect_equal(b[anio == 2019]$tasa, 11.038446846534, tolerance = 1e-9)   # tabla 7 del artículo
  expect_equal(a[anio == 2019]$tasa, 8.47167291847245, tolerance = 1e-9)
  expect_error(cmf_query("trauma", "egresos_deis", denominador = "fonasa"), "solo para GRD")
  f <- cmf_query("trauma", "grd", metric = "cruda", denominador = "fonasa", prevision = "FONASA")
  expect_false(anyNA(f$tasa))
  expect_true(is.na(cmf_query("trauma", "grd", metric = "cruda", denominador = "fonasa", prevision = "ISAPRE")$tasa[1]))
})

test_that("el panel fijo es un subconjunto, coincide en el primer año y no admite tasas por egresos", {
  skip_if_not(datos_ok())
  a <- cmf_query("patologia_maxilar", "grd", metric = "conteo"); b <- cmf_query("patologia_maxilar", "grd", metric = "conteo", panel = "fijo")
  expect_true(all(b$n <= a$n)); expect_equal(b[anio %in% c(2019, 2025)]$n, c(1439, 1729))
  expect_match(attr(cmf_query("trauma", "grd", metric = "egresos", panel = "fijo"), "cmf_query")$motivo_sin_tasa, "panel fijo")
  expect_match(cmf_code(b), 'panel = "fijo"', fixed = TRUE)
  expect_match(cmf_methods(b), "64 hospitales")
})

test_that("la lista de espera reproduce los totales publicados al 30-09-2026", {
  skip_if_not(datos_ok())
  o <- cmf_load("oferta_servicios")
  q <- cmf_espera_consultas(by = "servicio_salud", mes = "2026-09-01")
  expect_equal(q$casos[match(o$servicio_salud, q$servicio_salud)], as.numeric(o$consultas_nuevas_pendientes))
  # Cirugías: los 62.433 del manuscrito menos las 5.508 biopsias de piel (16-02-201).
  k <- cmf_espera_cirugias()
  expect_equal(sum(k$casos), 62433 - 5508)
  expect_equal(sum(o$cirugias_pendientes), 62433)
  expect_false("16-02-201" %in% cmf_load("dic_prestaciones_le")$codigo)
  expect_match(cmf_preguntar("¿cuántas cirugías en espera hay en Chile?")$parrafos[1], "56.925", fixed = TRUE)
  expect_equal(sum(cmf_espera_cirugias(by = "codigo")$casos), 56925)
  # La mediana no se combina entre especialidades.
  expect_true(all(is.na(cmf_espera_consultas()$mediana_dias)))
  expect_false(anyNA(cmf_espera_consultas("Patología oral")$mediana_dias))
  expect_error(cmf_espera_cirugias("trauma"), "Sin prestaciones")
})
