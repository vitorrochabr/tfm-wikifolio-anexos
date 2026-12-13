# ==============================================================================
# 01_auditoria_datos.R
# Descripción de la base, estados de las carteras (3.5.1), reglas de
# plausibilidad (3.5.2), datos faltantes (3.5.3) y comprobaciones de lectura.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
source("00_auditoria_investibilidad.R")
comprobar_paquetes()
suppressPackageStartupMessages(library(data.table))
dir_salida <- iniciar_ejecucion("01_auditoria_datos")

d <- leer_datos()

titulo("Estructura y resumen de la base")
cat("Carteras:", nrow(d), " Columnas:", ncol(d), "\n")
str(d)
print(summary(d))
cat("\nIdentificadores duplicados:", sum(duplicated(d$id)), "\n")

titulo("Datos faltantes por variable")
falt <- d[, lapply(.SD, function(x) sum(is.na(x)))]
print(data.table(variable = names(falt), faltantes = unlist(falt),
                 porcentaje = round(100 * unlist(falt) / nrow(d), 2)))

titulo("Edad de las carteras")
print(summary(d$Edad))

titulo("Gestores")
por_gestor <- d[, .N, by = gestor]
cat("Gestores distintos:", nrow(por_gestor), "\n")
cat("Máximo de carteras por gestor:", max(por_gestor$N), "\n")
cat("Porcentaje de carteras de gestores con más de una:",
    round(100 * sum(por_gestor[N > 1]$N) / nrow(d), 2), "\n")
print(table(cut(por_gestor$N, c(0, 1, 2, 5, 10, Inf),
                labels = c("1", "2", "3-5", "6-10", ">10"))))

titulo("Estados de las carteras (tabla 3.5)")
cat("Campo de perdida maxima para los estados:", columna_perdida_estado, "\n")
d <- clasificar_estados(d)
cat("Volatilidad a 3 años < 0,1 %:", sum(d$volatilidad_nula), "\n")
cat("Pérdida máxima <= -99 %:", sum(d$perdida_extrema), "\n")
cat("Ambas condiciones:", sum(d$volatilidad_nula & d$perdida_extrema), "\n")
print(table(d$estado, useNA = "ifany"))
cat("\nVolatilidad nula con P_3y igual a la comisión (-0,95 %):",
    d[volatilidad_nula == TRUE, sum(abs(P_3y + 0.0095) < 1e-4, na.rm = TRUE)], "\n")
cat("Pérdida extrema con P_3y igual a la comisión:",
    d[perdida_extrema == TRUE, sum(abs(P_3y + 0.0095) < 1e-4, na.rm = TRUE)], "\n")
cat("Pérdida extrema con P_3y = -100 %:",
    d[perdida_extrema == TRUE, sum(abs(P_3y + 1) < 1e-6, na.rm = TRUE)], "\n")
cat("Pérdida extrema con P_1y < -100 %:",
    d[perdida_extrema == TRUE, sum(P_1y < -1, na.rm = TRUE)], "\n")
cat("\nResumen por estado:\n")
for (e in levels(d$estado)) {
  cat("\n## Estado:", e, "\n")
  print(summary(d[estado == e, c(indicadores, "P_1y", "Capital", "Watch", "Edad"),
                  with = FALSE]))
}

titulo("Reglas de plausibilidad en las carteras activas (tabla 3.6)")
d <- marcar_plausibilidad(d)
cat("P_1y < -1:", sum(d$flag_P1y), "\n")
cat("V_3y > 3 (verificar en la web):", sum(d$flag_V3y), "\n")
cat("|BetaSP| > 5 (verificar en la web):", sum(d$flag_beta), "\n")
cat("Capital < 0 (todas las carteras):", sum(d$flag_capital_neg),
    " de ellas activas:", d[flag_capital_neg == TRUE, sum(estado == "activa")], "\n")
verificar <- d[flag_V3y | flag_beta, c("id", "estado", indicadores), with = FALSE]
cat("\nCarteras activas que hay que verificar en la web:\n")
print(verificar)
guardar_tabla(verificar, "carteras_a_verificar", dir_salida)

titulo("Comprobación de valores posiblemente mal leídos")
# Un número escrito en notación científica (p. ej., 1e-4) leído sin el
# exponente aparece como un entero pequeño. Se cuentan esos casos.
# En rendimientos y pérdidas, -1 (es decir, -100 %) es un valor posible.
tab_sosp <- data.table(variable = c(indicadores, "P_1y", "V_1y", "Sharpe", "Sortino"))
tab_sosp[, enteros_1_a_9 := vapply(variable, function(v) sum(d[[v]] %in% 1:9), numeric(1))]
tab_sosp[, enteros_menos9_a_menos1 := vapply(variable, function(v) sum(d[[v]] %in% -(1:9)), numeric(1))]
print(tab_sosp)
cat("\nActivas con V_3y >= 1 y P_3y igual a la comisión (posible lectura errónea):",
    d[estado == "activa", sum(V_3y >= 1 & abs(P_3y + 0.0095) < 1e-4, na.rm = TRUE)], "\n")
cat("Valores exactamente iguales a 1 en V_3y:", sum(d$V_3y == 1, na.rm = TRUE), "\n")

titulo("Capital y watchlistings")
cat("Capital igual a cero (todas):", round(100 * mean(d$Capital == 0, na.rm = TRUE), 2), "%\n")
print(d[, .(n = .N, capital_cero = round(100 * mean(Capital == 0, na.rm = TRUE), 2),
            capital_positivo = sum(Capital > 0, na.rm = TRUE),
            capital_1eur_o_mas = sum(Capital >= 1, na.rm = TRUE),
            watch_cero = round(100 * mean(Watch == 0, na.rm = TRUE), 2),
            watch_mediana = as.double(median(Watch, na.rm = TRUE))), by = estado])
cat("\nDistribución de los watchlistings en las activas (0 a 20):\n")
print(table(factor(pmin(d[estado == "activa"]$Watch, 21), levels = 0:21)))

titulo("Coherencia de investibilidad, capital positivo y certificado")
cat("Criterio analitico de invertible:", columnas_metadatos[["invertible"]], "(incluye certificados en cierre).\n")
aud_inv <- auditar_investibilidad(d)
print(aud_inv$resumen)
print(aud_inv$cruce_capital)
cat("\nContraste complementario con ISIN reportado en la ficha:\n")
print(aud_inv$cruce_certificado)
cat("\nEstado:", aud_inv$estado, "\n")
if (nrow(aud_inv$no_invertibles_con_capital)) {
  cat(if (aud_inv$estado == "cierre_documentado")
    "NOTA: casos con capital positivo en cierre documentado; incluidos por certificado, sin recodificar el estado actual.\n" else
    "ATENCION: no invertibles actuales con capital positivo. Revisar los casos no explicados por el cierre.\n")
  print(aud_inv$no_invertibles_con_capital)
}
if (nrow(aud_inv$invertibles_sin_isin_reportado))
  cat("ATENCION: invertibles sin ISIN reportado. Revisar la ficha y la definicion del campo.\n")
guardar(aud_inv, "auditoria_investibilidad", dir_salida)
guardar_tabla(aud_inv$resumen, "investibilidad_resumen", dir_salida)
guardar_tabla(aud_inv$cruce_capital, "investibilidad_por_capital", dir_salida)
guardar_tabla(aud_inv$por_estado, "investibilidad_por_capital_estado", dir_salida)
guardar_tabla(aud_inv$cruce_certificado, "investibilidad_por_certificado_isin", dir_salida)
guardar_tabla(aud_inv$no_invertibles_con_capital, "no_invertibles_con_capital_a_revisar", dir_salida)
guardar_tabla(aud_inv$capital_positivo_investibilidad_ausente, "capital_con_investibilidad_ausente", dir_salida)
guardar_tabla(aud_inv$invertibles_sin_isin_reportado, "invertibles_sin_isin_a_revisar", dir_salida)
writeLines(aud_inv$informe, file.path(dir_salida, "AUDITORIA_INVESTIBILIDAD.md"))

titulo("Faltantes a cinco años")
cat("Carteras con 5 años o más:", sum(d$Edad >= 5, na.rm = TRUE), "\n")
cat("  sin P_5y:", d[Edad >= 5, sum(is.na(P_5y))], "\n")
cat("  sin V_5y:", d[Edad >= 5, sum(is.na(V_5y))], "\n")
cat("Alpha faltante:", round(100 * mean(is.na(d$Alpha)), 2), "%\n")

titulo("Indicadores completos en las carteras activas")
act <- d[estado == "activa"]
cat("Activas:", nrow(act), "\n")
cat("Con los cuatro indicadores completos:",
    sum(complete.cases(act[, indicadores, with = FALSE])), "\n")
print(act[, lapply(.SD, function(x) round(100 * mean(is.na(x)), 2)),
          .SDcols = indicadores])

guardar(d, "datos_clasificados", dir_salida)
finalizar_ejecucion(dir_salida)
