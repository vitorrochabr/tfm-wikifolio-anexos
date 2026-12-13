# Preparacion de la ampliacion G4/G10; lectura de resultados, sin ajustes.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
source("00_funciones.R",encoding="UTF-8")
suppressPackageStartupMessages(library(mclust))
modulo <- "COMPLEMENTARES_2026-10-30/02_G4_G10"
source(file.path(modulo,"00_especificacion.R"),encoding="UTF-8")
stopifnot(!file.exists(file.path(modulo,"MANIFIESTO.rds")),
  !file.exists(file.path(modulo,"entradas_congeladas.rds")),!modo_prueba)
anterior <- "COMPLEMENTARES_2026-10-30/01_G2_G3_G7"
ma <- readRDS(file.path(anterior,"MANIFIESTO.rds"))
stopifnot(identical(ma$firma_principal,firma_entradas()),
  identical(ma$archivos_md5,tools::md5sum(names(ma$archivos_md5))))
f <- readRDS(file.path(anterior,"entradas_congeladas.rds"))
fuente <- f$fuentes[["exploracion"]]
lpa <- readRDS(fuente)
p <- especificacion_complementaria()
stopifnot(identical(p$G,c(4L,10L)),nrow(f$X_expl)==12333L,nrow(f$X_conf)==12638L,
  identical(colnames(f$X_expl),indicadores),usar_ruido,
  n_arranques==20L,n_arranques_secundario==20L,B_bootstrap==100L,
  tam_submuestra==2000L,jaccard_estable==.75,jaccard_disuelve==.50,umbral_ari==.65,
  semilla_em==p$semilla_em,semilla_bootstrap==p$semilla_bootstrap)
f$especificacion <- p
f$modelos <- lpa$modelos[as.character(p$G)]
for (g in p$G) {
  m <- f$modelos[[as.character(g)]]
  stopifnot(comprobar_modelo(m,g,"VVV",nrow(f$X_expl)),
    isTRUE(all.equal(m$data,f$X_expl)),
    m$modelName==lpa$tabla$modelo[lpa$tabla$G==g])
}
for (s in seq_len(p$n_arranques)) {
  set.seed(p$semilla_em+s)
  sub <- sort(sample(which(!f$ruido0),p$tam_submuestra))
  stopifnot(identical(sub,f$subconjuntos[[s]]))
}
entrada <- file.path(modulo,"entradas_congeladas.rds")
guardar_atomico(f,entrada)
codigo <- file.path(modulo,c("00_especificacion.R","ejecutar.R","preparar_entradas.R","consolidar.R",
  "01_Partidas_G4_G10.cmd","02_Bootstrap_G4_G10.cmd","03_Reavaliacao_G4_G10.cmd"))
archivos <- unique(c(unname(f$fuentes),codigo,entrada,
  file.path(anterior,c("00_motor.R","MANIFIESTO.rds","entradas_congeladas.rds")),
  file.path(anterior,"resultados",sprintf("ETAPA_%02d_COMPLETA.rds",1:3)),
  "../../documentacion/insumos_derivados/multiverso_regras_2026-10-30/REGLAS_DESCRIPTIVAS.rds",
  "../../documentacion/insumos_derivados/multiverso_regras_2026-10-30/TABLA_REGLAS_DESCRIPTIVA.csv",
  "resultados/06_estabilidad_bootstrap/20261029_125536355747/bootstrap.rds",
  "resultados/08_confirmacion/20261029_190535827033/confirmacion.rds",
  "../../documentacion/insumos_derivados/diagnostico_arranques_04_2026-10-29/diagnostico_20_arranques.csv",
  file.path(anterior,"resultados",sprintf("RESUMEN_ETAPA_%02d.csv",1:3))))
stopifnot(all(file.exists(archivos)))
manifest <- list(fecha=format(Sys.time(),tz="Europe/Budapest",usetz=TRUE),
  fecha_datos=as.character(fecha_referencia),especificacion=p,firma_principal=firma_entradas(),
  archivos_md5=tools::md5sum(archivos),version_R=as.character(getRversion()),RNGkind=RNGkind(),
  paquetes=vapply(c("mclust","clue","data.table"),function(x) as.character(packageVersion(x)),character(1)),
  mclust_options=mclust::mclust.options(),estado="Preparado; ampliacion real G4/G10 no ejecutada")
guardar_atomico(manifest,file.path(modulo,"MANIFIESTO.rds"))
writeLines(capture.output(str(manifest)),file.path(modulo,"MANIFIESTO.txt"))
writeLines(capture.output(sessionInfo()),file.path(modulo,"sessionInfo_preparacion.txt"))
cat("Entradas G4/G10 congeladas, sin estimacion. Codigo y resultados anteriores intactos.\n")
