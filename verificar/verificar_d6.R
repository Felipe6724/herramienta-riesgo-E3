# Verifica la pieza D6 con métodos independientes:
#   t de Newey-West de la media y del alfa  vs  sandwich::NeweyWest(prewhite = FALSE, adjust = FALSE)
#   alfa, beta y t clásico                   vs  lm()
#   GARCH por grilla                         vs  optim() sin restricción de grilla (solo informa)
# Uso (desde la raíz del repositorio): Rscript verificar/verificar_d6.R <carpeta_datos> <RUT>
suppressMessages(library(sandwich))
a <- commandArgs(TRUE)
salida_tmp <- file.path(tempdir(), "verif_d6")
commandArgs <- function(trailingOnly = TRUE) c(a[1], a[2], salida_tmp)   # corre la herramienta en esta sesión
source("herramienta_E3.R")
e <- r6[DM] - rf6[DM]; em <- rm6[DM] - rf6[DM]; L <- HAB[["NW_LAGS"]]
m0 <- lm(e ~ 1); m1 <- lm(e ~ em)
comp <- data.frame(
  cifra = c("T_CLASICO", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_NW"),
  herramienta = c(HAB[["T_CLASICO"]], HAB[["T_NW"]], HAB[["ALFA_ANUAL"]], HAB[["BETA"]], HAB[["T_ALFA_NW"]]),
  independiente = c(summary(m0)$coef[1, 3],
                    coef(m0)[[1]] / sqrt(NeweyWest(m0, lag = L, prewhite = FALSE, adjust = FALSE)[1, 1]),
                    252 * coef(m1)[[1]], coef(m1)[[2]],
                    coef(m1)[[1]] / sqrt(NeweyWest(m1, lag = L, prewhite = FALSE, adjust = FALSE)[1, 1])))
comp$coincide <- abs(comp$herramienta - comp$independiente) < 1e-8 * pmax(1, abs(comp$independiente))
print(comp, digits = 10)
# GARCH sin grilla: dónde estaría el óptimo si alfa y beta pudieran ser cualquier valor
nll <- function(p) { if (p[1] < 0 || p[2] < 0 || p[1] + p[2] >= 0.999) return(1e10)
  -logver(r_dm, var_garch(r_dm, p[1], p[2], s0_6)[1:n6]) }
o <- optim(c(0.05, 0.9), nll)
cat(sprintf("\nGARCH por grilla: alfa %.2f beta %.2f | sin grilla (optim): alfa %.4f beta %.4f, persistencia %.3f\n",
            GARCH_ALFA, GARCH_BETA, o$par[1], o$par[2], sum(o$par)))
