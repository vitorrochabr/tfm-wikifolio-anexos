# ==============================================================================
# 08_confirmacion.R
# Mitad de confirmación (3.8.3). Se usa una sola vez: se reestima el modelo
# elegido, se compara su partición con la clasificación del modelo de
# exploración (ARI) y se comprueba si la regla de decisión elige el mismo G.
# Se mantienen el volumen y la regla MCD de exploración (centro, covarianza
# robusta y corte); no se estima un nuevo MCD en la confirmación.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust)})
dir_salida <- iniciar_ejecucion("08_confirmacion")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
Xc <- div$X_conf
m0 <- lpa$modelo
G <- m0$G; modelo <- m0$modelName
cat("Carteras en la confirmación:", nrow(Xc), " Modelo:", modelo, " G =", G, "\n")

ruido0c <- if (usar_ruido) aplicar_regla_ruido(Xc, lpa$regla_ruido) else NULL
if (usar_ruido) cat("Ruido inicial en la confirmación:", sum(ruido0c), "\n")
if (usar_ruido) cat("Regla MCD e hipervolumen reutilizados de la exploracion.\n")

titulo("Clasificación con el modelo de exploración")
pred <- predict(m0, newdata = Xc)
print(table(pred$classification))

titulo("Reestimación del modelo elegido en la confirmación")
rej_fija <- rejilla_mclust(Xc,G=G,modelos=modelo,n_arr=n_arranques_secundario,
                           semilla=semilla_em,ruido=usar_ruido,Vinv=lpa$Vinv,ruido0=ruido0c)
mc <- tabla_por_G(Xc,rej_fija)$modelos[[as.character(G)]]
if(is.null(mc)) stop("El modelo fijado no pudo reestimarse en la confirmacion.")
print(summary(mc, parameters = TRUE))
rc <- resumen_solucion(mc)
cat("Entropía relativa:", round(rc$entropia, 4), " AvePP:", round(rc$avepp, 3), "\n")

titulo("Concordancia entre ambas particiones")
ari <- ari_seguro(mc$classification, pred$classification)
cat("ARI (el ruido cuenta como una etiqueta):", round(ari, 4), "\n")
ok <- mc$classification > 0 & pred$classification > 0
cat("ARI sin carteras de ruido en ninguna de las dos:",
    round(ari_seguro(mc$classification[ok], pred$classification[ok]), 4),
    " (n =", sum(ok), ")\n")
cat("Criterio fijado: ARI >=", umbral_ari, "->", ifelse(ari >= umbral_ari, "se cumple", "no se cumple"), "\n")
print(table(reestimado = mc$classification, exploracion = pred$classification))

titulo("Regla de decisión aplicada en la confirmación")
cat("Arranques:", n_arranques_secundario, "\n")
rejc <- rejilla_mclust(Xc, G = 1:G_max, n_arr = n_arranques_secundario,
                       semilla = semilla_em, ruido = usar_ruido,
                       Vinv = lpa$Vinv, ruido0 = ruido0c)
tpgc <- tabla_por_G(Xc, rejc)
print(tpgc$tabla, digits = 4)
reglac <- aplicar_regla(tpgc$tabla)
cat("\nG elegido en la exploración:", G, " en la confirmación:", reglac$G,
    "->", ifelse(reglac$G == G, "coinciden", "no coinciden"), "\n")

guardar(list(pred = pred, modelo_conf = mc, ari = ari, rejilla = rejc,
             tabla = tpgc$tabla, regla = reglac, ruido0 = ruido0c,
             regla_ruido = lpa$regla_ruido, Vinv = lpa$Vinv),
        "confirmacion", dir_salida)
finalizar_ejecucion(dir_salida)
