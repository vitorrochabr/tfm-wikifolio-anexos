# ==============================================================================
# 04_lpa_exploracion.R
# Estimación del LPA en la mitad de exploración (3.7): rejilla de modelos,
# arranques múltiples, criterios por número de perfiles, comparación entre
# modelos diagonales y elipsoidales y regla de decisión.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
dir_salida <- iniciar_ejecucion("04_lpa_exploracion")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
X <- div$X_expl
cat("Carteras en la exploración:", nrow(X), " Indicadores:", ncol(X), "\n")

titulo("Componente de ruido: inicialización")
regla_ruido <- if (usar_ruido) estimar_regla_ruido(X) else NULL
ruido0 <- if (usar_ruido) aplicar_regla_ruido(X, regla_ruido) else NULL
Vinv <- if (usar_ruido) hypvol(X, reciprocal = TRUE) else NULL
if (usar_ruido) {
  cat("Carteras marcadas como ruido inicial:", sum(ruido0),
      sprintf("(%.2f %%)\n", 100 * mean(ruido0)))
  cat("Inversa del hipervolumen (Vinv):", Vinv, "\n")
}

titulo("Rejilla de modelos con arranques múltiples")
cat("Modelos:", length(modelos_mclust), " G:", 1, "a", G_max,
    " Arranques:", n_arranques, " Submuestra:", tam_submuestra, "\n\n")
rej <- rejilla_mclust(X, G = 1:G_max, n_arr = n_arranques, semilla = semilla_em,
                      ruido = usar_ruido, Vinv = Vinv, ruido0 = ruido0)
cat("\nArranques válidos:", rej$n_validos, "\n")
cat("\nBIC máximo por modelo y G (mclust: mayor es mejor):\n")
print(round(rej$bic, 1))
cat("\nNúmero de arranques que alcanzan el máximo:\n")
print(rej$n_alcanzan)
cat("\nCombinaciones no estimables (NA):", sum(is.na(rej$bic)), "\n")
print(which(is.na(rej$bic), arr.ind = TRUE))
guardar_tabla(data.table(G = rownames(rej$bic), round(rej$bic, 2)), "bic_rejilla", dir_salida)

titulo("Diagonales frente a elipsoidales (3.7.3)")
diag_mejor <- apply(rej$bic[, modelos_diagonales, drop = FALSE], 1, max, na.rm = TRUE)
elip <- setdiff(modelos_mclust, modelos_diagonales)
elip_mejor <- apply(rej$bic[, elip, drop = FALSE], 1, max, na.rm = TRUE)
print(data.table(G = rej$G, mejor_diagonal = round(diag_mejor, 1),
                 mejor_elipsoidal = round(elip_mejor, 1),
                 diferencia = round(elip_mejor - diag_mejor, 1)))

titulo("Mejor modelo para cada G: criterios de calidad")
tpg <- tabla_por_G(X, rej)
print(tpg$tabla, digits = 4)
guardar_tabla(tpg$tabla, "criterios_por_G", dir_salida)
for (g in names(tpg$modelos)) {
  r <- resumen_solucion(tpg$modelos[[g]])
  cat("\nG =", g, " modelo", r$modelo, "\n")
  cat("  Proporciones de los perfiles:", round(r$prop_gauss, 4),
      " ruido:", round(r$prop_ruido, 4), "\n")
  cat("  AvePP:", round(r$avepp, 3), "\n")
}

titulo("Regla de decisión")
regla <- aplicar_regla(tpg$tabla)
modelo <- tpg$modelos[[as.character(regla$G)]]

titulo("Solución elegida")
print(summary(modelo, parameters = TRUE))
r <- resumen_solucion(modelo)
cat("\nEntropía relativa:", round(r$entropia, 4), "\n")
cat("AvePP:", round(r$avepp, 4), "\n")
cat("Proporción asignada al ruido:", round(r$prop_ruido, 4), "\n")
cat("\nTabla de clasificación (media de las probabilidades a posteriori por perfil asignado):\n")
K <- ncol(modelo$z)
clase <- ifelse(modelo$classification == 0, K, modelo$classification)
tc <- t(sapply(seq_len(K), function(k) colMeans(modelo$z[clase == k, , drop = FALSE])))
dimnames(tc) <- list(asignado = c(seq_len(modelo$G), if (K > modelo$G) "ruido"),
                     probabilidad = c(seq_len(modelo$G), if (K > modelo$G) "ruido"))
print(round(tc, 3))

largo <- data.table(G = rep(rej$G, times = ncol(rej$bic)),
                    modelo = rep(colnames(rej$bic), each = nrow(rej$bic)),
                    BIC = as.vector(rej$bic))
fig <- ggplot2::ggplot(largo[!is.na(BIC)], ggplot2::aes(G, BIC, colour = modelo)) +
  ggplot2::geom_line() + ggplot2::geom_point(size = 1) +
  ggplot2::scale_x_continuous(breaks = rej$G) +
  ggplot2::labs(x = "Número de perfiles", y = "BIC", colour = "Modelo") +
  ggplot2::theme_minimal()
guardar_figura(fig, "bic_por_modelo", dir_salida)

guardar(list(rejilla = rej, tabla = tpg$tabla, modelos = tpg$modelos,
             regla = regla, modelo = modelo, ruido0 = ruido0, Vinv = Vinv,
             regla_ruido = regla_ruido),
        "lpa_exploracion", dir_salida)
finalizar_ejecucion(dir_salida)
