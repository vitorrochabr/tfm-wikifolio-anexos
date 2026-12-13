# ==============================================================================
# 03_division_y_transformacion.R
# Muestra analítica, división en mitades por gestor (3.8.3), redundancia entre
# métricas (3.6.1), transformaciones (3.5.4) y estandarización (3.5.5).
# Los parámetros se estiman solo en la mitad de exploración.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
source("00_clustvarsel.R")
comprobar_paquetes(c(paquetes_necesarios, "clustvarsel"))
suppressPackageStartupMessages(library(data.table))
dir_salida <- iniciar_ejecucion("03_division_y_transformacion")

d <- ultimo_resultado("01_auditoria_datos", "datos_clasificados.rds")

titulo("División en mitades por gestor")
# La división se hace sobre todos los gestores, de modo que las carteras con
# volatilidad nula o pérdida extrema también quedan asignadas a una mitad.
div <- dividir_por_gestor(d$gestor, semilla_division)
d[, mitad := factor(ifelse(gestor %in% div$exploracion, "exploracion", "confirmacion"),
                    levels = c("exploracion", "confirmacion"))]
cat("Semilla:", semilla_division, "\n")
cat("Gestores en exploración:", length(div$exploracion),
    " en confirmación:", length(div$confirmacion), "\n")
print(table(d$mitad, d$estado))
fwrite(data.table(gestor = div$exploracion), file.path(dir_salida, "gestores_exploracion.csv"))
fwrite(data.table(gestor = div$confirmacion), file.path(dir_salida, "gestores_confirmacion.csv"))

titulo("Muestra analítica del LPA")
d[, capital_corr := fifelse(flag_capital_neg, NA_real_, Capital)]
d[, excl_P1y := flag_P1y]
d[, excl_error := id %in% ids_error_confirmado]
d[, completa := Reduce(`&`, lapply(.SD, is.finite)), .SDcols = indicadores]
d[, analitica := estado == "activa" & !excl_P1y & !excl_error & completa]
flujo <- data.table(
  paso = c("Directorio", "Activas", "Tras plausibilidad", "Tras faltantes"),
  n = c(nrow(d), sum(d$estado == "activa"),
        sum(d$estado == "activa" & !d$excl_P1y & !d$excl_error),
        sum(d$analitica)))
print(flujo)
cat("Excluidas por P_1y < -1:", sum(d$estado == "activa" & d$excl_P1y), "\n")
cat("Excluidas por error confirmado:", sum(d$estado == "activa" & d$excl_error), "\n")
cat("Excluidas por faltantes en los indicadores:",
    sum(d$estado == "activa" & !d$excl_P1y & !d$excl_error & !d$completa), "\n")
print(table(d$mitad[d$analitica]))
guardar_tabla(flujo, "flujo_muestra", dir_salida)

titulo("Carteras activas excluidas por faltantes frente a incluidas (capítulo 4)")
comp <- d[estado == "activa" & !excl_P1y & !excl_error]
print(comp[, .(n = .N, edad_media = mean(Edad, na.rm = TRUE),
               edad_mediana = as.double(median(Edad, na.rm = TRUE)),
               P_3y_mediana = as.double(median(P_3y, na.rm = TRUE)),
               P_1y_mediana = as.double(median(P_1y, na.rm = TRUE))), by = completa])

expl <- d[analitica == TRUE & mitad == "exploracion"]
conf <- d[analitica == TRUE & mitad == "confirmacion"]

titulo("Redundancia entre métricas candidatas (Spearman, carteras activas)")
cat("Mitad de exploración:\n")
print(round(cor(expl[, metricas_candidatas, with = FALSE], method = "spearman",
                use = "pairwise.complete.obs"), 3))
cat("\nTodas las activas de la muestra analítica:\n")
print(round(cor(d[analitica == TRUE, metricas_candidatas, with = FALSE],
                method = "spearman", use = "pairwise.complete.obs"), 3))
cat("\n|Sortino| > 20 en las activas analíticas:",
    sum(abs(d[analitica == TRUE]$Sortino) > 20, na.rm = TRUE), "\n")

titulo("Transformaciones estimadas en la exploración")
vars_trans <- c(indicadores, "P_1y")
expl_p1y <- expl[is.finite(P_1y)]
par <- estimar_transformaciones(expl, indicadores)
par["P_1y"] <- estimar_transformaciones(expl_p1y, "P_1y")
for (v in names(par)) {
  cat(sprintf("%-9s tipo = %-3s lambda = %s media = %.4f dt = %.4f\n", v, par[[v]]$tipo,
              ifelse(is.na(par[[v]]$lambda), "-", sprintf("%.4f", par[[v]]$lambda)),
              par[[v]]$media, par[[v]]$dt))
}

X_expl <- aplicar_transformaciones(expl, par[indicadores])
X_conf <- aplicar_transformaciones(conf, par[indicadores])
rownames(X_expl) <- expl$id; rownames(X_conf) <- conf$id

titulo("Asimetría antes y después de transformar (exploración)")
print(data.table(indicador = indicadores,
                 original = sapply(indicadores, function(v) asimetria(expl[[v]])),
                 transformado = apply(X_expl, 2, asimetria)))
cat("\nResumen de los indicadores transformados y estandarizados:\n")
cat("Exploración:\n"); print(summary(X_expl))
cat("Confirmación:\n"); print(summary(X_conf))

P1y_expl <- aplicar_transformaciones(expl, par["P_1y"])[, 1]
P1y_conf <- aplicar_transformaciones(conf, par["P_1y"])[, 1]

titulo("Comprobacion de indicadores con clustvarsel (3.6.3)")
cat("Solo exploracion; G =", paste(clustvarsel_G, collapse = ", "), "\n")
cat("Diagnostico auxiliar: no cambia los cuatro indicadores del LPA.\n")
clv <- comprobar_indicadores_clustvarsel(X_expl)
print(clv$resumen)
print(clv$pasos)
guardar(clv, "clustvarsel", dir_salida)
guardar_tabla(clv$resumen, "clustvarsel_indicadores", dir_salida)
guardar_tabla(clv$pasos, "clustvarsel_pasos", dir_salida)
writeLines(clv$informe, file.path(dir_salida, "CLUSTVARSEL_INFORME.md"))

guardar(list(d = d, div = div, par = par, X_expl = X_expl, X_conf = X_conf,
             expl = expl, conf = conf, P1y_expl = P1y_expl, P1y_conf = P1y_conf),
        "division", dir_salida)
finalizar_ejecucion(dir_salida)
