# Compara las 20 métricas del D4 y D5 de resultados_E3.csv con las pautas comentadas del curso.
# Las pautas NO están en el repositorio (son material del curso): se indica dónde están.
# Uso: Rscript verificar/comparar_con_pautas.R <carpeta_datos> <RUT> <resultados_E3.csv> <carpeta_con_las_pautas>
a <- commandArgs(TRUE)
dir <- a[1]; rut <- a[2]; res <- a[3]; pautas <- a[4]
ca <- read.csv(file.path(dir, "carteras_E3.csv"), colClasses = "character")
cart <- data.frame(id = ca$id[ca$rut == rut], peso = as.numeric(ca$peso[ca$rut == rut]))
source(file.path(pautas, "pauta_desafio4_comentada.r"))
par <- read.csv(file.path(dir, "parametros_riesgo.csv"), colClasses = c(inicio = "character"))
s <- retornos_cartera(dir, cart)
o4 <- riesgo_desde_retornos(s$fecha, s$rp, par, rm = s$rm)$riesgo
source(file.path(pautas, "pauta_desafio5_comentada.r"))
o5 <- resolver_d5(dir, cart = cart)$resultados
m <- merge(read.csv(res), rbind(o4, o5), by = "metrica", suffixes = c("_herramienta", "_pauta"))
m$dif_relativa <- abs(m$valor_herramienta - m$valor_pauta) / pmax(abs(m$valor_pauta), 1e-12)
m$coincide <- m$dif_relativa < 1e-4          # el profesor tolera 0,01% = 1e-4
print(m, digits = 10, row.names = FALSE)
cat(sprintf("\n%d de %d métricas del D4 y D5 coinciden con las pautas\n", sum(m$coincide), nrow(m)))
