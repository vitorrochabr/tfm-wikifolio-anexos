# Congelacion antes de estimar los nuevos modelos distales.
Sys.setlocale("LC_CTYPE","English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
source("00_funciones.R",encoding="UTF-8")
suppressPackageStartupMessages(library(data.table))
base<-"COMPLEMENTARES_2026-10-30/03_Capital_atencao"
source("COMPLEMENTARES_2026-10-30/01_G2_G3_G7/00_motor.R",encoding="UTF-8")
stopifnot(!file.exists(file.path(base,"MANIFIESTO.rds")),!modo_prueba)
fuente_div<-"resultados/03_division_y_transformacion/20261029_020135663934_continuidad_sin_reestimacion/division.rds"
fuente_lpa<-"resultados/04_lpa_exploracion/20261029_103248083487/lpa_exploracion.rds"
fuente_g9<-"resultados/11_variables_distales/20261030_123213909342/distales.rds"
div<-readRDS(fuente_div);lpa<-readRDS(fuente_lpa)
meta<-readRDS("resultados/04_lpa_exploracion/20261029_103248083487/ejecucion.rds")
stopifnot(identical(meta$firma,firma_entradas()),nrow(div$expl)==12333L,nrow(div$conf)==12638L,
  nrow(div$X_expl)==12333L,nrow(div$X_conf)==12638L,all(c("capital_corr","Watch","invertible") %in% names(div$d)))
Gs<-c(2L,3L,4L,7L,10L)
modelos<-lpa$modelos[as.character(Gs)]
referencias<-vapply(modelos,function(m) fijar_referencia(m$classification,m$G),character(1))
hipotesis<-list()
G<-3L;m<-modelos[["3"]]
dimension<-ncol(div$X_expl)
cent<-t(vapply(1:G,function(k) colSums(m$z[,k]*div$X_expl)/sum(m$z[,k]),numeric(dimension)))
colnames(cent)<-colnames(div$X_expl)
score<-(cent[,"V_3y"]-cent[,"Drawdown"])/2
eficiencia<-vapply(1:G,function(k) median(div$expl$P_3y[m$classification==k])/
  median(div$expl$V_3y[m$classification==k]),numeric(1))
hipotesis[["3"]]<-c(H1=paste0("perfil_",which.max(score)),H2=paste0("perfil_",which.max(eficiencia)))
stopifnot(referencias[["3"]]=="perfil_1",hipotesis[["3"]][["H1"]]=="perfil_3",
  hipotesis[["3"]][["H2"]]==referencias[["3"]])
nom<-data.frame(G=Gs,referencia=unname(referencias),
  H1=ifelse(Gs==3L,hipotesis[["3"]][["H1"]],NA_character_),
  H2=ifelse(Gs==3L,hipotesis[["3"]][["H2"]],NA_character_),
  regla="referencia modal mas numerosa; H1/H2 solo G3 por reglas originales")
data.table::fwrite(nom,file.path(base,"REFERENCIAS_HIPOTESIS_FIJADAS.csv"),na="NA")
data.table::fwrite(data.frame(perfil=paste0("perfil_",1:3),score_H1=score,razon_H2=eficiencia),
  file.path(base,"REGLAS_H1_H2_G3.csv"))
boots<-list()
for(g in Gs) {
  sub<-if(g %in% c(2L,3L,7L)) "01_G2_G3_G7" else "02_G4_G10"
  files<-file.path("COMPLEMENTARES_2026-10-30",sub,"resultados",paste0("G",g),"02",sprintf("remuestra_%03d.rds",1:100))
  stopifnot(all(file.exists(files)),isTRUE(all.equal(modelos[[as.character(g)]]$data,div$X_expl)))
  boots[[as.character(g)]]<-files
}
f<-list(fecha_decision=format(Sys.time(),tz="Europe/Budapest",usetz=TRUE),fecha_datos="2026-10-28",
  G=Gs,division=div,modelos=modelos,referencias=referencias,hipotesis=hipotesis,
  bootstrap=boots,fonte_distais_G9=fuente_g9,
  poblaciones="identicas al 11; BCH antes del filtro; estados observados; ruido fuera de modelos",
  familias="H1/ref solo G3, H2=ref no estimada; pares separados por G/modelo/mitad; sin control global entre G")
guardar_atomico(f,file.path(base,"entradas_congeladas.rds"))
codigo<-file.path(base,c("00_motor_distais.R","ejecutar.R","preparar_entradas.R"))
archivos<-c(fuente_div,fuente_lpa,fuente_g9,codigo,
  "COMPLEMENTARES_2026-10-30/01_G2_G3_G7/00_motor.R",
  "COMPLEMENTARES_2026-10-30/04_Capital_atencao_todos_Gs.cmd",
  file.path(base,c("entradas_congeladas.rds","REFERENCIAS_HIPOTESIS_FIJADAS.csv","REGLAS_H1_H2_G3.csv")),unlist(boots,use.names=FALSE))
manifest<-list(fecha=f$fecha_decision,fecha_datos=f$fecha_datos,G=Gs,firma_principal=firma_entradas(),
  archivos_md5=tools::md5sum(archivos),version_R=as.character(getRversion()),RNGkind=RNGkind(),
  paquetes=vapply(c("data.table","mclust","MASS","sandwich","lmtest","emmeans"),
    function(x) as.character(packageVersion(x)),character(1)))
stopifnot(all(!is.na(manifest$archivos_md5)))
guardar_atomico(manifest,file.path(base,"MANIFIESTO.rds"))
writeLines(capture.output(sessionInfo()),file.path(base,"sessionInfo_preparacion.txt"))
writeLines(capture.output(str(manifest)),file.path(base,"MANIFIESTO.txt"))
print(nom,row.names=FALSE)
cat("Entradas congeladas. Ningun modelo distal real nuevo fue estimado.\n")
