# Consultas: agrupaciones, años sin población y unidad de cada fuente.

hay_cubo <- function() !is.null(tryCatch(cmf_load("cubo"), error = function(e) NULL))

test_that("filtrar por agrupación no devuelve el total del módulo", {
  skip_if(!isTRUE(hay_cubo()))
  q_all <- cmf_query("trauma", fuente = "egresos_deis", years = 2010:2012, by = "agrupacion", metric = "conteo", suppress = FALSE)
  q_one <- cmf_query("trauma", fuente = "egresos_deis", years = 2010:2012, agrupacion = "Tejidos duros", by = character(0),
                     metric = "conteo", suppress = FALSE)
  expect_equal(q_one$n, q_all[agrupacion == "Tejidos duros"]$n)
})

test_that("las tasas poblacionales excluyen los años sin población INE", {
  skip_if(!isTRUE(hay_cubo()))
  pob_anios <- unique(cmf_load("poblacion")$anio)
  anios <- intersect(2001:2003, unique(cmf_load("cubo")[fuente == "egresos_deis"]$anio))
  skip_if(all(anios %in% pob_anios), "todos los años tienen población")
  q <- cmf_query("infecciones", fuente = "egresos_deis", years = anios, by = character(0), metric = "cruda", suppress = FALSE)
  qa <- cmf_query("infecciones", fuente = "egresos_deis", years = intersect(anios, pob_anios), by = character(0),
                  metric = "cruda", suppress = FALSE)
  expect_equal(q$tasa, qa$tasa)
  expect_true(length(attr(q, "cmf_query")$anios_sin_poblacion) > 0)
})

test_that("unidad de conteo por fuente", {
  expect_equal(cmf_unidad("defunciones_deis"), "Defunciones")
  expect_equal(cmf_unidad("grd"), "Egresos")
  expect_equal(metric_label("ajustada", 1e5, "Defunciones"), "Defunciones por 100.000 habitantes, ajustada por edad")
})
