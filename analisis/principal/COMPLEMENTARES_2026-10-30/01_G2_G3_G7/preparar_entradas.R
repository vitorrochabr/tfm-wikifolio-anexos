# Preparacion unica por GPT: lee resultados originales, no estima modelos.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
source("00_configuracion.R", encoding = "UTF-8")
source("00_funciones.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(mclust))
modulo <- "COMPLEMENTARES_2026-10-30/01_G2_G3_G7"
source(file.path(modulo, "00_motor.R"), encoding = "UTF-8")
stopifnot(!modo_prueba, !file.exists(file.path(modulo, "MANIFIESTO.rds")),
  !file.exists(file.path(modulo, "entradas_congeladas.rds")))
fuentes <- c(
  division = "resultados/03_division_y_transformacion/20261029_020135663934_continuidad_sin_reestimacion/division.rds",
  exploracion = "resultados/04_lpa_exploracion/20261029_103248083487/lpa_exploracion.rds",
  metadata04 = "resultados/04_lpa_exploracion/20261029_103248083487/ejecucion.rds")
div <- readRDS(fuentes[["division"]]); lpa <- readRDS(fuentes[["exploracion"]])
meta <- readRDS(fuentes[["metadata04"]])
stopifnot(identical(meta$firma, firma_entradas()), meta$estado == "completada",
  nrow(div$X_expl) == 12333L, nrow(div$X_conf) == 12638L,
  identical(colnames(div$X_expl), indicadores), usar_ruido,
  n_arranques == 20L, n_arranques_secundario == 20L,
  B_bootstrap == 100L, tam_submuestra == 2000L,
  jaccard_estable == .75, jaccard_disuelve == .50, umbral_ari == .65,
  semilla_em == 20010531L, semilla_bootstrap == 20010532L,
  !length(intersect(unique(div$expl$gestor), unique(div$conf$gestor))))
p <- especificacion_complementaria()
modelos <- lpa$modelos[as.character(p$G)]
for (g in p$G) {
  m <- modelos[[as.character(g)]]
  stopifnot(comprobar_modelo(m, g, "VVV", nrow(div$X_expl)),
    isTRUE(all.equal(m$data, div$X_expl)),
    m$modelName == lpa$tabla$modelo[lpa$tabla$G == g])
}
stopifnot(length(lpa$rejilla$subconjuntos) == p$n_arranques,
  identical(lpa$ruido0, lpa$rejilla$ruido0), identical(lpa$Vinv, lpa$rejilla$Vinv))
for (s in seq_len(p$n_arranques)) {
  set.seed(p$semilla_em + s)
  sub <- sort(sample(which(!lpa$ruido0), p$tam_submuestra))
  stopifnot(identical(sub, lpa$rejilla$subconjuntos[[s]]))
}
entrada <- list(especificacion = p, X_expl = div$X_expl, X_conf = div$X_conf,
  gestores_expl = div$expl$gestor, gestores_conf = div$conf$gestor,
  ids_expl = div$expl$id, ids_conf = div$conf$id,
  transformaciones = div$par, division = div$div,
  modelos = modelos, ruido0 = lpa$ruido0, Vinv = lpa$Vinv,
  regla_ruido = lpa$regla_ruido, subconjuntos = lpa$rejilla$subconjuntos,
  arranques_originales = lpa$rejilla$arranque,
  tabla_original = lpa$tabla, fuentes = fuentes)
archivo <- file.path(modulo, "entradas_congeladas.rds")
guardar_atomico(entrada, archivo)
codigo <- file.path(modulo, c("00_motor.R", "ejecutar.R", "preparar_entradas.R",
  "01_Diagnostico_20_partidas.cmd", "02_Bootstrap_por_gestor.cmd", "03_Reavaliacao_metade_reutilizada.cmd"))
archivos <- c(unname(fuentes), codigo, archivo)
manifest <- list(fecha = format(Sys.time(), tz = "Europe/Budapest", usetz = TRUE),
  especificacion = p, firma_principal = firma_entradas(), archivos_md5 = tools::md5sum(archivos),
  version_R = as.character(getRversion()), RNGkind = RNGkind(),
  paquetes = vapply(c("mclust", "clue", "data.table"), function(x) as.character(packageVersion(x)), character(1)),
  mclust_options = mclust::mclust.options(), estado = "Preparado; ningun ajuste complementario real ejecutado")
guardar_atomico(manifest, file.path(modulo, "MANIFIESTO.rds"))
writeLines(capture.output(sessionInfo()), file.path(modulo, "sessionInfo_preparacion.txt"))
writeLines(capture.output(str(manifest)), file.path(modulo, "MANIFIESTO.txt"))
cat("Entradas congeladas sin estimacion. Firma principal intacta.\n")
