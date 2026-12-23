suppressMessages(library(data.table)); source("R/funciones.R")
set.seed(5); anio <- 2002:2025; den <- rep(1.6e7, 24)
eta <- log(3e-5) + log(1.10) * (anio - 2002) + (log(0.94) - log(1.10)) * pmax(0, anio - 2016) + log(0.6) * (anio %in% 2020:2021)
tA <- 100 * (exp((14 * log(1.10) + 9 * log(0.94)) / 23) - 1)
r <- rbindlist(lapply(1:150, function(s) {
  n <- MASS::rnegbin(24, mu = den * exp(eta), theta = 80)
  a <- joinpoint_nb(data.table(anio, n, den), B = 0); b <- joinpoint_nb(data.table(anio, n, den), B = 199)
  f <- function(jp, met) data.table(met = met, k = jp$n_quiebres, q = paste(jp$quiebres, collapse = ";"),
    c1 = if (jp$n_quiebres == 1) jp$segmentos$cpa_li[1] <= 10 & jp$segmentos$cpa_ls[1] >= 10 else NA,
    c2 = if (jp$n_quiebres == 1) jp$segmentos$cpa_li[2] <= -6 & jp$segmentos$cpa_ls[2] >= -6 else NA,
    cA = jp$aapc$aapc_li <= tA & jp$aapc$aapc_ls >= tA)
  rbind(f(a, "modelo"), f(b, "bootstrap"))
}))
fwrite(r, "validacion/simulacion_cobertura_resultados.csv")
print(r[, .(series = .N, pct_1_quiebre = mean(k == 1), quiebre_2015_2017 = mean(q %in% c("2015","2016","2017")),
            cob_tramo1 = mean(c1, na.rm = TRUE), cob_tramo2 = mean(c2, na.rm = TRUE), cob_aapc = mean(cA)), by = met])
