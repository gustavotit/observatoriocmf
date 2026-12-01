# Defunciones DEIS (causa básica) y módulo de cáncer oral y orofaríngeo.

pipeline_dir <- file.path(testthat::test_path(), "..", "..", "pipeline", "R")
skip_if_not(dir.exists(pipeline_dir), "Pruebas del pipeline: solo desde el repositorio")
for (f in list.files(pipeline_dir, pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
library(data.table)
root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
cfg <- load_config(root)
dicts <- load_dictionaries(cfg)

defunciones_raw <- function() {
  data.table(ANO_DEF = c("2010", "2010", "2015", "2015", "2020"),
             FECHA_DEF = c("2010-03-01", "2010-05-02", "2015-07-03", "2015-01-09", "2020-12-31"),
             GLOSA_SEXO = c("Hombre", "Mujer", "Hombre", "Mujer", "Hombre"),
             EDAD_TIPO = c("1", "1", "2", "1", "1"), EDAD_CANT = c("67", "81", "5", "45", "59"),
             CODIGO_COMUNA_RESIDENCIA = c("13101", "8101", "1101", "5101", "13114"),
             GLOSA_REG_RES = "", DIAG1 = c("C021", "C01X", "P071", "C099", "C07"), DIAG2 = "",
             LUGAR_DEFUNCION = "Hospital o Clínica")
}

test_that("armoniza defunciones: año, edad según EDAD_TIPO, causa básica y actividad Defunción", {
  expect_equal(source_kind(cfg$sources$defunciones_deis), "defunciones")
  h <- harmonize_events(defunciones_raw(), cfg$colmaps$defunciones_deis, cfg, dicts, "defunciones")
  expect_equal(h$ev$anio, c(2010L, 2010L, 2015L, 2015L, 2020L))
  expect_equal(h$ev$edad_min, c(67, 81, 0, 45, 59))           # 5 meses = 0 años
  expect_equal(h$ev$grupo_edad_5, c("65-69", "80+", "0-4", "45-49", "55-59"))
  expect_true(all(h$ev$actividad == "Defunción") && all(h$ev$fallecido))
  expect_true(all(is.na(h$ev$dias_estada)) && all(is.na(h$ev$sector)))
  expect_equal(h$ev$region, c(13L, 8L, 1L, 5L, 13L))
})

test_that("clasifica cáncer oral por sitio: base de lengua es orofaringe y las defunciones no tienen procedimientos", {
  h <- harmonize_events(defunciones_raw(), cfg$colmaps$defunciones_deis, cfg, dicts, "defunciones")
  mod <- Filter(function(m) m$id == "cancer_oral", cfg$modules)[[1]]
  r <- build_module_cases(h, mod, "defunciones_deis", dicts, cfg)
  expect_equal(r$casos$subgrupo, c("Lengua móvil", "Base de lengua y amígdala lingual", "Amígdala", "Glándulas salivales mayores"))
  expect_true(all(is.na(r$casos$n_proc)))
  expect_false("Glándulas salivales mayores" %in% unlist(mod$subgrupos_principales))
})

test_that("EDAD_TIPO 0 (ignorado) deja la edad sin dato", {
  raw <- defunciones_raw()[1:2]
  raw[2, `:=`(EDAD_TIPO = "0", EDAD_CANT = "0")]
  h <- harmonize_events(raw, cfg$colmaps$defunciones_deis, cfg, dicts, "defunciones")
  expect_equal(h$ev$edad_min, c(67, NA))
})

test_that("oficial + preliminar: cada año desde un archivo y sin el año en curso incompleto", {
  expect_false(es_preliminar(list(version = "x", archivo = "C:/d/DEFUNCIONES_FUENTE_DEIS_1990_2023_CIFRAS_OFICIALES.csv")))
  expect_true(es_preliminar(list(version = "DEFUNCIONES_FUENTE_DEIS_2024_2026_29092026.csv")))
  qcs <- list(
    list(version = "prel", preliminar = TRUE, anios = list(2023, 2024, 2025, 2026),
         cobertura = list(`2023` = "2023-12-31", `2024` = "2024-12-31", `2025` = "2025-12-30", `2026` = "2026-09-29")),
    list(version = "oficial", preliminar = FALSE, anios = list(2022, 2023),
         cobertura = list(`2022` = "2022-12-31", `2023` = "2023-12-31")))
  p <- plan_anios_defunciones(qcs)
  expect_equal(sort(p[usar == TRUE & version == "oficial"]$anio), c(2022L, 2023L))
  expect_equal(sort(p[usar == TRUE & version == "prel"]$anio), c(2024L, 2025L))
  expect_match(p[version == "prel" & anio == 2026]$motivo, "incompleto")
  expect_match(p[version == "prel" & anio == 2023]$motivo, "cubierto")
})
