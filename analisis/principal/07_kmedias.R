# ==============================================================================
# 07_kmedias.R
# Concordancia con K-medias (3.8.2), como análisis de sensibilidad descriptivo.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
dir_salida <- iniciar_ejecucion("07_kmedias")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
X <- div$X_expl
m0 <- lpa$modelo
G <- m0$G

set.seed(semilla_kmedias)
km <- kmeans(X, centers = G, nstart = kmedias_nstart, iter.max = 100)
print(km)

titulo("Concordancia con el LPA")
cl_lpa <- m0$classification
cat("ARI con todas las carteras (el ruido cuenta como una etiqueta):",
    round(ari_seguro(cl_lpa, km$cluster), 4), "\n")
no_ruido <- cl_lpa > 0
cat("ARI sin las carteras asignadas al ruido:",
    round(ari_seguro(cl_lpa[no_ruido], km$cluster[no_ruido]), 4),
    " (n =", sum(no_ruido), ")\n")
cat("\nTabla cruzada (filas: LPA; columnas: K-medias):\n")
print(table(LPA = cl_lpa, Kmedias = km$cluster))

guardar(km, "kmedias", dir_salida)
finalizar_ejecucion(dir_salida)
