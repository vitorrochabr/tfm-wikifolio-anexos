# ==============================================================================
# 09_multiverso.R
# Análisis multiverso (3.8.4): indicadores (4 o 4 + P_1y) x ruido (con o sin)
# x unidad (todas las carteras o una por gestor). En cada especificación se
# aplica la misma regla de decisión. El ARI se calcula sobre las mismas
# carteras en las dos particiones y el ruido cuenta como una etiqueta.
# Robustez: al menos 4 de las 7 alternativas con el mismo G y ARI >= 0,65.
# Adenda 29/10/2026, anterior al 04: sensibilidad adicional sin Drawdown,
# mismas filas de exploracion y 20 arranques; NO cuenta entre las siete.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
sensibilidad_sin_drawdown <- function(X4, clasificacion_principal, G_principal) {
  if (!is.matrix(X4) || !is.numeric(X4) || any(!is.finite(X4)) ||
      !identical(colnames(X4), indicadores) || !"Drawdown" %in% colnames(X4))
    stop("La sensibilidad requiere los cuatro indicadores finitos de la exploracion.")
  ids <- rownames(X4)
  if (is.null(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      !identical(names(clasificacion_principal), ids) || anyNA(clasificacion_principal))
    stop("La sensibilidad requiere las mismas carteras y etiquetas principales alineadas por ID.")
  if (!isTRUE(usar_ruido)) stop("La sensibilidad registrada incluye el componente de ruido.")
  inicio <- Sys.time()
  # Se conservan las filas y los parametros de transformacion del 03.
  # No se recuperan casos incompletos ni se consulta la confirmacion.
  X3 <- X4[, colnames(X4) != "Drawdown", drop = FALSE]
  stopifnot(identical(rownames(X3), ids), ncol(X3) == 3L)
  # Misma regla de inicializacion que el 04, estimada en el espacio de 3D.
  regla_ruido <- estimar_regla_ruido(X3)
  ruido0 <- aplicar_regla_ruido(X3, regla_ruido)
  Vinv <- mclust::hypvol(X3, reciprocal = TRUE)
  cat("Sensibilidad adicional sin Drawdown. Carteras:", nrow(X3), "\n")
  cat("G: 1 a", G_max, "; familias:", length(modelos_mclust),
      "; arranques:", n_arranques, "; ruido: TRUE\n")
  rej <- rejilla_mclust(X3, G = 1:G_max, modelos = modelos_mclust,
                        n_arr = n_arranques, tam = tam_submuestra,
                        semilla = semilla_em, ruido = usar_ruido,
                        ruido0 = ruido0, Vinv = Vinv)
  tpg <- tabla_por_G(X3, rej)
  print(tpg$tabla, digits = 4)
  regla <- aplicar_regla(tpg$tabla)
  modelo <- tpg$modelos[[as.character(regla$G)]]
  if (is.null(modelo) || length(modelo$classification) != length(ids) ||
      anyNA(modelo$classification)) stop("Clasificacion incompleta en sensibilidad sin Drawdown.")
  cl3 <- modelo$classification
  if (!is.null(names(cl3)) && !identical(names(cl3), ids))
    stop("Orden de IDs inesperado en la clasificacion sin Drawdown.")
  names(cl3) <- ids
  # Se comparan TODAS las filas; 0 (ruido) participa como otra etiqueta.
  ari <- ari_seguro(unname(clasificacion_principal), unname(cl3))
  resumen <- data.frame(especificacion = "3_sin_Drawdown", G = regla$G,
    modelo = regla$modelo, G_principal = G_principal,
    mismo_G = regla$G == G_principal, n_comparadas = length(ids), ARI = ari,
    ruido = TRUE, ruido_principal_n = sum(clasificacion_principal == 0),
    ruido_sensibilidad_n = sum(cl3 == 0), cuenta_para_4_de_7 = FALSE)
  fin <- Sys.time()
  list(resumen = resumen, criterios = tpg$tabla, regla = regla, modelo = modelo,
    rejilla = rej, regla_ruido = regla_ruido,
    asignaciones = data.frame(id = ids, principal = unname(clasificacion_principal),
                              sin_Drawdown = unname(cl3)),
    metadatos = list(mitad = "exploracion", ids = ids, indicadores = colnames(X3),
      G = 1:G_max, familias = modelos_mclust, n_arranques = n_arranques,
      semilla = semilla_em, tam_submuestra = tam_submuestra,
      transformaciones = "Parametros guardados en el 03, sin reestimar",
      ruido_como_etiqueta_en_ARI = TRUE, cuenta_para_4_de_7 = FALSE,
      comparacion_BIC_entre_dimensiones = FALSE, inicio = inicio, fin = fin,
      segundos = as.numeric(difftime(fin, inicio, units = "secs"))))
}

dir_salida <- iniciar_ejecucion("09_multiverso")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
X4 <- div$X_expl
X5 <- cbind(X4, P_1y = div$P1y_expl)
gestores <- div$expl$gestor
cl0 <- lpa$modelo$classification
names(cl0) <- rownames(X4)
G0 <- lpa$regla$G

set.seed(semilla_multiverso)
una_por_gestor <- sort(vapply(split(seq_len(nrow(X4)), gestores),
                              function(i) if (length(i) == 1) i else sample(i, 1),
                              integer(1)))

especs <- CJ(indicadores = c("4", "4+P_1y"), ruido = c(TRUE, FALSE),
             unidad = c("todas", "una_por_gestor"), sorted = FALSE)
especs[, principal := indicadores == "4" & ruido == usar_ruido & unidad == "todas"]
print(especs)

resultados <- list()
for (e in seq_len(nrow(especs))) {
  sp <- especs[e]
  titulo(sprintf("Especificación %d: indicadores %s, ruido %s, unidad %s",
                 e, sp$indicadores, sp$ruido, sp$unidad))
  if (sp$principal) {
    resultados[[e]] <- data.table(sp, G = G0, modelo = lpa$regla$modelo,
                                  n_comparadas = nrow(X4), ARI = 1)
    cat("Solución principal (script 04).\n")
    next
  }
  Xs <- if (sp$indicadores == "4") X4 else X5
  filas <- if (sp$unidad == "todas") seq_len(nrow(Xs)) else una_por_gestor
  Xs <- Xs[filas, , drop = FALSE]
  Xs <- Xs[complete.cases(Xs), , drop = FALSE]
  cat("Carteras:", nrow(Xs), "\n")
  rej <- rejilla_mclust(Xs, G = 1:G_max, n_arr = n_arranques_secundario,
                        semilla = semilla_em, ruido = sp$ruido)
  tpg <- tabla_por_G(Xs, rej)
  print(tpg$tabla, digits = 4)
  regla <- aplicar_regla(tpg$tabla)
  m <- tpg$modelos[[as.character(regla$G)]]
  ids <- rownames(Xs)
  ari <- ari_seguro(cl0[ids], m$classification)
  cat("ARI frente a la principal:", round(ari, 4), " (n =", length(ids), ")\n")
  resultados[[e]] <- data.table(sp, G = regla$G, modelo = regla$modelo,
                                n_comparadas = length(ids), ARI = ari)
}

titulo("Resumen del multiverso")
res <- rbindlist(resultados)
res[, mismo_G := G == G0]
res[, cumple := mismo_G & ARI >= umbral_ari]
print(res)
n_ok <- res[principal == FALSE, sum(cumple)]
cat("\nAlternativas que cumplen (mismo G y ARI >=", umbral_ari, "):", n_ok, "de 7\n")
cat("Criterio de robustez (al menos", min_alternativas, "de 7):",
    ifelse(n_ok >= min_alternativas, "se cumple", "no se cumple"), "\n")
guardar_tabla(res, "multiverso", dir_salida)

fig <- ggplot2::ggplot(res, ggplot2::aes(x = ARI, y = reorder(
  paste(indicadores, ifelse(ruido, "con ruido", "sin ruido"), unidad, sep = " | "), ARI))) +
  ggplot2::geom_vline(xintercept = umbral_ari, linetype = 2) +
  ggplot2::geom_point(ggplot2::aes(shape = mismo_G), size = 3) +
  ggplot2::labs(x = "ARI frente a la solución principal", y = NULL,
                shape = "Mismo G") + ggplot2::theme_minimal()
guardar_figura(fig, "multiverso", dir_salida, ancho = 8, alto = 4)

guardar(res, "multiverso", dir_salida)
titulo("Sensibilidad adicional: tres indicadores, sin Drawdown (fuera del 4 de 7)")
sens_dd <- sensibilidad_sin_drawdown(X4, cl0, G0)
print(sens_dd$resumen)
guardar(sens_dd, "sensibilidad_sin_Drawdown", dir_salida)
guardar_tabla(sens_dd$resumen, "sensibilidad_sin_Drawdown_resumen", dir_salida)
guardar_tabla(sens_dd$criterios, "sensibilidad_sin_Drawdown_criterios", dir_salida)
guardar_tabla(sens_dd$asignaciones, "sensibilidad_sin_Drawdown_asignaciones", dir_salida)
writeLines(c("# Sensibilidad adicional sin Drawdown", "",
  "Mismas carteras de exploracion y transformaciones guardadas en el 03.",
  paste("Indicadores:", paste(sens_dd$metadatos$indicadores, collapse = ", ")),
  paste("G seleccionado:", sens_dd$resumen$G, "; G principal:", G0),
  paste("ARI frente a la principal, incluido el ruido como etiqueta:", sens_dd$resumen$ARI),
  paste("Carteras comparadas:", sens_dd$resumen$n_comparadas),
  paste("Arranques:", sens_dd$metadatos$n_arranques),
  "Esta especificacion NO forma parte del criterio de cuatro de siete alternativas.",
  "No se comparan directamente los BIC de modelos con tres y cuatro indicadores."),
  file.path(dir_salida, "SENSIBILIDAD_SIN_DRAWDOWN.md"))
finalizar_ejecucion(dir_salida)
