# Solo lectura y exportacion de resultados ya estimados. Sin nuevos ajustes.
unir_reglas_diagnosticos <- function(reglas, diagnosticos) {
  stopifnot(!anyDuplicated(diagnosticos$G),all(reglas$G %in% diagnosticos$G))
  pos <- match(reglas$G,diagnosticos$G)
  cbind(reglas,diagnosticos[pos,setdiff(names(diagnosticos),"G"),drop=FALSE])
}

consolidar_archivos <- function() {
  nuevo <- "COMPLEMENTARES_2026-10-30/02_G4_G10/resultados"
  previo <- "COMPLEMENTARES_2026-10-30/01_G2_G3_G7/resultados"
  for (carpeta in c(nuevo,previo)) for(e in 1:3) {
    if(!file.exists(file.path(carpeta,sprintf("ETAPA_%02d_COMPLETA.rds",e))))
      stop("Falta terminar etapa ",e," en ",carpeta)
  }
  reglas <- readRDS("../../documentacion/insumos_derivados/multiverso_regras_2026-10-30/REGLAS_DESCRIPTIVAS.rds")$reglas
  d <- list()
  for (carpeta in c(previo,nuevo)) {
    s1 <- data.table::fread(file.path(carpeta,"RESUMEN_ETAPA_01.csv"),data.table=FALSE)
    s2 <- data.table::fread(file.path(carpeta,"RESUMEN_ETAPA_02.csv"),data.table=FALSE)
    s3 <- data.table::fread(file.path(carpeta,"RESUMEN_ETAPA_03.csv"),data.table=FALSE)
    for(g in s1$G) {
      r1<-s1[s1$G==g,,drop=FALSE];r2<-s2[s2$G==g,,drop=FALSE];r3<-s3[s3$G==g,,drop=FALSE]
      d[[as.character(g)]]<-data.frame(G=g,partidas_maximo=r1$alcanza_maximo,
        partidas_validas=r1$validos,Jaccard_min=min(r2$media,na.rm=TRUE),
        Jaccard_max=max(r2$media,na.rm=TRUE),perfiles_estables=sum(r2$media>=.75,na.rm=TRUE),
        perfiles_disueltos=sum(r2$media<.50,na.rm=TRUE),
        bootstrap_ajustes_validos=min(r2$ajustes_validos),ARI=r3$ARI_con_ruido,
        cumple_ARI=r3$cumple_ARI,origen="exploracion posterior, G fijo")
    }
  }
  boot9<-readRDS("resultados/06_estabilidad_bootstrap/20261029_125536355747/bootstrap.rds")
  conf9<-readRDS("resultados/08_confirmacion/20261029_190535827033/confirmacion.rds")
  diag9<-data.table::fread("../../documentacion/insumos_derivados/diagnostico_arranques_04_2026-10-29/diagnostico_20_arranques.csv",data.table=FALSE)
  j9<-colMeans(boot9$jaccard,na.rm=TRUE)
  d[["9"]]<-data.frame(G=9L,partidas_maximo=sum(diag9$alcanza_maximo_tol_001),
    partidas_validas=sum(is.finite(diag9$BIC)),Jaccard_min=min(j9),Jaccard_max=max(j9),
    perfiles_estables=sum(j9>=.75),perfiles_disueltos=sum(j9<.50),
    bootstrap_ajustes_validos=sum(complete.cases(boot9$jaccard)),ARI=conf9$ari,
    cumple_ARI=conf9$ari>=.65,origen="principal; diagnostico de partidas posterior")
  diagnosticos<-do.call(rbind,d)
  tabla<-unir_reglas_diagnosticos(reglas,diagnosticos)
  out<-file.path(nuevo,"CONSOLIDADO")
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  data.table::fwrite(tabla,file.path(out,"COMPARACION_REGLAS_Y_DIAGNOSTICOS.csv"))
  data.table::fwrite(diagnosticos,file.path(out,"DIAGNOSTICOS_POR_G.csv"))
  lineas<-c("# Para Claude — reglas y diagnosticos de soluciones fijas",
    "",paste("Consolidado:",format(Sys.time(),tz="Europe/Budapest",usetz=TRUE)),
    "Base de datos: 28/10/2026. Ampliacion especificada el 30/10/2026. Exploracion posterior.",
    "", "| Regla | G | Maximo/20 | Jaccard medio min-max | Estables/G | Disueltos | ARI |",
    "|---|---:|---:|---|---:|---:|---:|")
  for(i in seq_len(nrow(tabla))) {
    r<-tabla[i,]
    lineas<-c(lineas,sprintf("| %s | %d | %d/20 | %.6f - %.6f | %d/%d | %d | %.6f |",
      r$regla,r$G,r$partidas_maximo,r$Jaccard_min,r$Jaccard_max,r$perfiles_estables,
      r$G,r$perfiles_disueltos,r$ARI))
  }
  lineas<-c(lineas,"",
    "Jaccard estable >=0,75 y disuelto <0,50, por media de cada perfil. ARI de referencia >=0,65.",
    "Maximo repetido: tolerancia 0,01 BIC; mayoria >10/20. Los conteos validos estan en los CSV.",
    "El maximo BIC de G10 es el maximo dentro de G=1..10, en el limite superior investigado.",
    "Las reglas se aplicaron descriptivamente a la tabla original de exploracion, sin nuevos ajustes para elegir G.",
    "Los diagnosticos posteriores mantienen G y familia fijos; no prueban que cada regla seleccione el mismo G en nuevas muestras.",
    "La mitad de confirmacion ya habia sido utilizada. No es una nueva validacion independiente.",
    "Las reglas del codo al 10% y maximo ICL seleccionan el mismo G7 y comparten sus diagnosticos.",
    "G2 queda en DIAGNOSTICOS_POR_G.csv como comparacion adicional, no como seleccion de estas seis reglas.",
    "La principal G9 y el multiverso de siete especificaciones del 09 permanecen sin cambios.",
    "Capital y atencion con G3 no se han implementado ni ejecutado en esta ampliacion.",
    "", "Antes de incorporar cifras al texto, pasar las nuevas salidas G4/G10 al GPT para su auditoria.")
  writeLines(lineas,file.path(out,"PARA_CLAUDE_MULTIVERSO_RESULTADOS.md"),useBytes=TRUE)
  cat("Consolidado descriptivo preparado en ",out,"\n",sep="")
  invisible(tabla)
}
