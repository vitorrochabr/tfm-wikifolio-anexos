# ==============================================================================
# 05_blrt.R
# Prueba de razón de verosimilitudes por bootstrap paramétrico (3.7.2).
# Se calcula dentro de la familia de covarianza elegida, comparando G-1 frente
# a G hasta G frente a G+1. La función de mclust no admite el componente de
# ruido, por lo que se calcula sin él; supone independencia entre carteras.
# Es un diagnóstico auxiliar y no modifica la elección del script 04.
# Puede tardar varias horas.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
dir_salida <- iniciar_ejecucion("05_blrt")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
X <- div$X_expl
G <- lpa$regla$G
modelo <- lpa$regla$modelo
cat("Familia:", modelo, " G elegido:", G, " Réplicas:", nboot_blrt, "\n")

set.seed(semilla_em)
sub <- sort(sample(nrow(X), min(tam_submuestra, nrow(X))))
blrt <- mclustBootstrapLRT(X, modelName = modelo, nboot = nboot_blrt,
                           maxG = max(G, 1), verbose = TRUE,
                           initialization = list(subset = sub))
titulo("Resultado de la BLRT")
print(blrt)

guardar(blrt, "blrt", dir_salida)
finalizar_ejecucion(dir_salida)
