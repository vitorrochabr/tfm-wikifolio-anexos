# ==============================================================================
# 10_descripcion_perfiles.R
# Descripción de los perfiles (3.8.8 y 3.10): centroides ponderados por las
# probabilidades a posteriori con intervalos del bootstrap por gestor, medianas
# en la escala original, correlaciones dentro de cada perfil, distancias entre
# centroides, regla de nombres, identificación de los perfiles de H1 y H2,
# gráfico de perfiles, HJ-Biplot y MclustDR.
# Real Money y posicion del ranking por perfil y estado, solo descriptivos.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust); library(ggplot2)})
dir_salida <- iniciar_ejecucion("10_descripcion_perfiles")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
boot <- tryCatch(ultimo_resultado("06_estabilidad_bootstrap", "bootstrap.rds"),
                 error = function(e) { cat("Sin resultados del bootstrap: no habrá intervalos.\n"); NULL })
X <- div$X_expl
expl <- copy(div$expl)
m <- lpa$modelo
G <- m$G
z <- m$z
expl[, perfil := factor(ifelse(m$classification == 0, "ruido",
                               paste0("perfil_", m$classification)),
                        levels = c(paste0("perfil_", 1:G), "ruido"))]

titulo("Tamaño de los perfiles (asignación modal)")
referencia <- fijar_referencia(m$classification, G)
cat("Referencia fijada en la exploracion, antes de los desenlaces:", referencia, "\n")
print(expl[, .(n = .N, porcentaje = round(100 * .N / nrow(expl), 2)), by = perfil][order(perfil)])
cat("\nTamaño estimado (suma de las probabilidades a posteriori):\n")
print(round(colSums(z), 1))

titulo("Centroides en puntuaciones z (medias ponderadas)")
cent <- t(sapply(1:G, function(k) colSums(z[, k] * X) / sum(z[, k])))
dimnames(cent) <- list(paste0("perfil_", 1:G), colnames(X))
print(round(cent, 3))
tab_cent <- as.data.table(as.table(cent))
setnames(tab_cent, c("perfil", "indicador", "media_z"))
if (!is.null(boot)) {
  li <- apply(boot$centroides, c(2, 3), quantile, 0.025, na.rm = TRUE)
  ls <- apply(boot$centroides, c(2, 3), quantile, 0.975, na.rm = TRUE)
  tab_cent[, ic_inf := as.vector(li)]
  tab_cent[, ic_sup := as.vector(ls)]
  cat("\nIntervalos al 95 % (percentiles de", sum(complete.cases(boot$jaccard)),
      "remuestras por gestor):\n")
  print(tab_cent)
}
guardar_tabla(tab_cent, "centroides_z", dir_salida)

titulo("Distancia entre centroides (desviaciones típicas)")
print(round(as.matrix(dist(cent)), 3))

titulo("Medianas en la escala original por perfil asignado")
vars_orig <- c(indicadores, "P_1y", "V_1y", "Sharpe", "Sortino", "RetRisk", "Edad")
med <- expl[, lapply(.SD, function(x) as.double(median(x, na.rm = TRUE))),
            by = perfil, .SDcols = vars_orig][order(perfil)]
print(med)
guardar_tabla(med, "medianas_originales", dir_salida)

titulo("Real Money y posicion en el ranking: descripcion por perfil y estado")
cat("Proporciones entre sellos observados; ausentes no equivalen a FALSE.\n")
cat("Ranking: posicion publicada, no score; solo posiciones positivas finitas.\n")
meta_perfil <- resumir_metadatos_grupos(expl, "perfil")
meta_perfil[, mitad := "exploracion"]
meta_estado <- resumir_metadatos_grupos(div$d[mitad == "exploracion"], "estado")
meta_estado[, mitad := "exploracion"]
print(meta_perfil)
print(meta_estado)
guardar_tabla(meta_perfil, "real_money_ranking_por_perfil", dir_salida)
guardar_tabla(meta_estado, "real_money_ranking_por_estado", dir_salida)
cat("Los estados se resumen en todas las carteras de exploracion, incluidas las activas excluidas del LPA.\n")
cat("\nResumen completo por perfil asignado:\n")
for (p in levels(expl$perfil)) {
  cat("\n##", p, "\n")
  print(summary(expl[perfil == p, vars_orig, with = FALSE]))
}

titulo("Correlaciones entre indicadores dentro de cada perfil (ponderadas)")
for (k in 1:G) {
  cat("\nPerfil", k, "\n")
  print(round(cov.wt(X, wt = z[, k] / sum(z[, k]), cor = TRUE)$cor, 3))
}

titulo("Regla de nombres (|media z| >= 0,5)")
cat("En Drawdown un valor z alto indica una pérdida máxima menor (Drawdown <= 0).\n\n")
for (k in 1:G) {
  rasgos <- character(0)
  for (j in colnames(cent)) {
    v <- cent[k, j]
    if (abs(v) >= umbral_nombre_z) rasgos <- c(rasgos, sprintf("%s %s (%.2f)",
                                       ifelse(v > 0, "alto", "bajo"), j, v))
  }
  cat("Perfil", k, ":", if (length(rasgos)) paste(rasgos, collapse = "; ") else
    "ningún indicador se aleja 0,5 DT de la media", "\n")
}

titulo("Perfiles de las hipótesis (adenda del 25/10/2026)")
riesgo <- (cent[, "V_3y"] - cent[, "Drawdown"]) / 2
cat("Puntuación de riesgo extremo (media de z de V_3y y de la magnitud de la pérdida):\n")
print(round(riesgo, 3))
perfil_H1 <- names(which.max(riesgo))
ef <- expl[perfil != "ruido", .(mediana_P3y = as.double(median(P_3y)),
                                mediana_V3y = as.double(median(V_3y))), by = perfil]
ef[, cociente := mediana_P3y / mediana_V3y]
print(ef[order(perfil)])
perfil_H2 <- as.character(ef$perfil[which.max(ef$cociente)])
cat("\nPerfil de riesgo extremo (H1):", perfil_H1, "\n")
cat("Perfil más eficiente (H2):", perfil_H2, "\n")

titulo("Gráfico de perfiles")
fig <- ggplot(tab_cent, aes(indicador, media_z, colour = perfil, group = perfil)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(position = position_dodge(0.3)) +
  geom_point(size = 2, position = position_dodge(0.3)) +
  labs(x = NULL, y = "Media estandarizada (z)", colour = "Perfil") + theme_minimal()
if (!is.null(boot)) fig <- fig + geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup),
                                               width = 0.15, position = position_dodge(0.3))
guardar_figura(fig, "grafico_perfiles", dir_salida)

titulo("HJ-Biplot")
sv <- svd(X)
J <- sv$u %*% diag(sv$d); H <- sv$v %*% diag(sv$d)
inercia <- sv$d^2 / sum(sv$d^2)
cat("Inercia por dimensión (%):", round(100 * inercia, 2), "\n")
cat("Inercia de las dos primeras:", round(100 * sum(inercia[1:2]), 2), "%\n")
cal_col <- rowSums(H[, 1:2]^2) / rowSums(H^2)
names(cal_col) <- colnames(X)
cat("\nCalidad de representación de los indicadores en el plano 1-2:\n")
print(round(cal_col, 3))
cal_fil <- rowSums(J[, 1:2]^2) / pmax(rowSums(J^2), 1e-12)
cat("\nCalidad de representación de las carteras en el plano 1-2:\n")
print(summary(cal_fil))
cent_proj <- cent %*% sv$v[, 1:2]
cat("\nCoordenadas de los centroides (filas suplementarias):\n")
print(round(cent_proj, 3))
puntos <- data.table(d1 = J[, 1], d2 = J[, 2], perfil = expl$perfil)
set.seed(semilla_kmedias)
if (nrow(puntos) > 5000) puntos <- puntos[sample(.N, 5000)]
# Los vectores se multiplican por un factor común para dibujarlos junto a las
# carteras; se conservan los ángulos y las longitudes relativas.
factor_h <- 0.9 * max(abs(J[, 1:2])) / max(abs(H[, 1:2]))
cat("\nFactor común aplicado a los vectores en el gráfico:", signif(factor_h, 4), "\n")
flechas <- data.table(indicador = colnames(X), d1 = factor_h * H[, 1], d2 = factor_h * H[, 2])
centros <- data.table(perfil = rownames(cent), d1 = cent_proj[, 1], d2 = cent_proj[, 2])
fig_hj <- ggplot() +
  geom_point(data = puntos, aes(d1, d2, colour = perfil, shape = perfil), alpha = 0.15) +
  stat_ellipse(data = puntos[perfil != "ruido"], aes(d1, d2, colour = perfil), level = 0.95) +
  geom_segment(data = flechas, aes(0, 0, xend = d1, yend = d2),
               arrow = arrow(length = unit(0.2, "cm"))) +
  geom_text(data = flechas, aes(d1, d2, label = indicador), vjust = -0.5) +
  geom_point(data = centros, aes(d1, d2), size = 4, shape = 21, fill = "white") +
  geom_text(data = centros, aes(d1, d2, label = perfil), vjust = 1.8, size = 3) +
  labs(x = sprintf("Dimensión 1 (%.1f %%)", 100 * inercia[1]),
       y = sprintf("Dimensión 2 (%.1f %%)", 100 * inercia[2])) +
  scale_shape_manual(values = setNames(rep(c(16,17,15,18,3,4,7,8,9,10,1),
    length.out = nlevels(expl$perfil)), levels(expl$perfil))) +
  coord_equal() + theme_minimal()
guardar_figura(fig_hj, "hj_biplot", dir_salida, ancho = 8, alto = 7)

titulo("Direcciones de reducción de dimensión (MclustDR)")
if (G < 2L) {
  cat("Un solo perfil: no hay separacion entre perfiles que representar con MclustDR.\n")
} else {
  m_visual <- m
  if (ncol(m$z) > G) {
    # Visualizar la parte gaussiana estimada, sin reajustar ni renumerar perfiles.
    ok <- m$classification > 0
    m_visual$data <- X[ok, , drop = FALSE]
    m_visual$n <- sum(ok)
    m_visual$z <- m$z[ok, seq_len(G), drop = FALSE]
    m_visual$z <- m_visual$z / rowSums(m_visual$z)
    m_visual$classification <- m$classification[ok]
    m_visual$parameters$pro <- m$parameters$pro[seq_len(G)]
    m_visual$parameters$pro <- m_visual$parameters$pro / sum(m_visual$parameters$pro)
    m_visual$parameters$Vinv <- NULL
    m_visual$hypvol <- NA_real_
  }
  dr <- MclustDR(m_visual)
  print(summary(dr))
  png(file.path(dir_salida, "mclustdr.png"), width = 2400, height = 2000, res = 300)
  tryCatch(plot(dr, what = "scatterplot"), finally = dev.off())
}

asignacion <- data.table(id = expl$id, gestor = expl$gestor, perfil = expl$perfil, z)
guardar(list(centroides = cent, tabla_centroides = tab_cent, medianas = med,
             metadatos_por_perfil = meta_perfil, metadatos_por_estado = meta_estado,
             perfil_H1 = perfil_H1, perfil_H2 = perfil_H2, referencia = referencia,
             asignacion = asignacion),
        "perfiles", dir_salida)
finalizar_ejecucion(dir_salida)
