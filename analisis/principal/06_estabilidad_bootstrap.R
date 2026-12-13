# ==============================================================================
# 06_estabilidad_bootstrap.R
# Estabilidad de los perfiles (3.8.1): remuestras por gestor, con el modelo y el
# número de perfiles fijados. El índice de Jaccard se calcula solo sobre las
# carteras presentes en cada remuestra, contadas una vez, y los perfiles se
# alinean con los originales por máxima superposición. Se guardan los
# centroides y las probabilidades alineadas para los intervalos (scripts 10 y 11).
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
dir_salida <- iniciar_ejecucion("06_estabilidad_bootstrap")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
X <- div$X_expl
gestores <- div$expl$gestor
m0 <- lpa$modelo
G <- m0$G; modelo <- m0$modelName
ruido <- usar_ruido
cl0 <- m0$classification
cat("Modelo fijado:", modelo, " G =", G, " Remuestras:", B_bootstrap, "\n")

por_gestor <- split(seq_len(nrow(X)), gestores)
lista_g <- names(por_gestor)
jac <- matrix(NA_real_, B_bootstrap, G, dimnames = list(NULL, paste0("perfil_", 1:G)))
centroides <- array(NA_real_, c(B_bootstrap, G, ncol(X)),
                    dimnames = list(NULL, paste0("perfil_", 1:G), colnames(X)))
remuestras <- vector("list", B_bootstrap)

for (b in seq_len(B_bootstrap)) {
  t0 <- Sys.time()
  set.seed(semilla_bootstrap + b)
  elegidos <- sample(lista_g, length(lista_g), replace = TRUE)
  idx <- unlist(por_gestor[elegidos], use.names = FALSE)
  Xb <- X[idx, , drop = FALSE]
  r0 <- if (ruido) lpa$ruido0[idx] else NULL
  cand <- if (ruido) which(!r0) else seq_along(idx)
  sub <- sort(sample(cand, min(tam_submuestra, length(cand))))
  mb <- tryCatch(ajustar_mclust(Xb, G, modelo, sub, ruido, r0, lpa$Vinv),
                 error = function(e) NULL)
  if (is.null(mb) || is.null(mb$z)) { cat("Remuestra", b, "sin solución\n"); next }
  unico <- !duplicated(idx)
  ids <- idx[unico]
  clb <- mb$classification[unico]
  zb <- mb$z
  tab <- table(factor(cl0[ids], levels = 1:G), factor(clb, levels = 1:G))
  asig <- as.integer(clue::solve_LSAP(tab, maximum = TRUE))
  mapa <- integer(G); mapa[asig] <- 1:G
  cl_al <- clb; cl_al[clb > 0] <- mapa[clb[clb > 0]]
  z_al <- zb
  z_al[, mapa] <- zb[, 1:G, drop = FALSE]
  jac[b, ] <- jaccard_perfiles(cl0[ids], cl_al, G)
  # Jaccard compara IDs unicos; las medias y el BCH conservan las
  # multiplicidades del bootstrap, sin convertirlo en submuestreo.
  for (k in 1:G) centroides[b, k, ] <- colSums(z_al[, k] * Xb) / sum(z_al[, k])
  cl_todas <- mb$classification
  cl_todas[cl_todas > 0] <- mapa[cl_todas[cl_todas > 0]]
  remuestras[[b]] <- list(ids = idx, z = z_al, cl = cl_todas)
  cat(sprintf("Remuestra %d de %d: %.1f s, Jaccard medio %.3f\n", b, B_bootstrap,
              as.numeric(difftime(Sys.time(), t0, units = "secs")), mean(jac[b, ])))
}

titulo("Índice de Jaccard por perfil")
if (!any(complete.cases(jac))) stop("Ninguna remuestra bootstrap produjo todos los perfiles.")
cat("Remuestras con solución:", sum(complete.cases(jac)), "de", B_bootstrap, "\n\n")
print(summary(jac))
res <- data.table(perfil = colnames(jac),
                  media = colMeans(jac, na.rm = TRUE),
                  mediana = apply(jac, 2, median, na.rm = TRUE),
                  p_estable = colMeans(jac >= jaccard_estable, na.rm = TRUE),
                  p_disuelto = colMeans(jac < jaccard_disuelve, na.rm = TRUE))
res[, lectura := fifelse(media >= jaccard_estable, "estable",
                         fifelse(media < jaccard_disuelve, "se disuelve", "intermedio"))]
print(res)
guardar_tabla(res, "jaccard_resumen", dir_salida)
guardar_tabla(as.data.table(jac), "jaccard_remuestras", dir_salida)

titulo("Centroides en las remuestras (puntuaciones z)")
for (k in 1:G) {
  cat("\nPerfil", k, "\n")
  print(apply(centroides[, k, ], 2, quantile, probs = c(0.025, 0.5, 0.975), na.rm = TRUE))
}

guardar(list(jaccard = jac, centroides = centroides, remuestras = remuestras),
        "bootstrap", dir_salida)
finalizar_ejecucion(dir_salida)
