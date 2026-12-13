Sys.setlocale("LC_CTYPE","English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
source("00_funciones.R",encoding="UTF-8")
comprobar_paquetes(c("data.table","mclust","MASS","sandwich","lmtest","emmeans"))
suppressPackageStartupMessages({library(data.table);library(mclust)})
base <- "COMPLEMENTARES_2026-10-30/03_Capital_atencao"
source("COMPLEMENTARES_2026-10-30/01_G2_G3_G7/00_motor.R",encoding="UTF-8")
source(file.path(base,"00_motor_distais.R"),encoding="UTF-8")
args <- commandArgs(trailingOnly=TRUE)
if(length(args)>1L || (length(args)==1L && args!="verificar")) stop("Argumento no reconocido")

principal_distales <- function() {
  ma <- readRDS(file.path(base,"MANIFIESTO.rds"))
  stopifnot(identical(ma$firma_principal,firma_entradas()),
    identical(ma$archivos_md5,tools::md5sum(names(ma$archivos_md5))),
    identical(ma$version_R,as.character(getRversion())),identical(ma$RNGkind,RNGkind()))
  versiones<-vapply(names(ma$paquetes),function(x) as.character(packageVersion(x)),character(1))
  stopifnot(identical(ma$paquetes,versiones))
  archivo <- file.path(base,"entradas_congeladas.rds")
  f <- readRDS(archivo);huella<-unname(tools::md5sum(archivo))
  if(identical(args,"verificar")) {
    cat("VERIFICACION APROBADA. G=",paste(f$G,collapse=","),"; referencias fijadas; ningun modelo distal ejecutado.\n",sep="")
    return(invisible(TRUE))
  }
  salida<-file.path(base,"resultados");dir.create(salida,recursive=TRUE,showWarnings=FALSE)
  completo<-file.path(salida,"DISTALES_COMPLETOS.rds")
  if(file.exists(completo)) {
    stopifnot(identical(readRDS(completo)$huella,huella))
    cat("Etapa ya concluida. No se reestiman modelos.\n");return(invisible(TRUE))
  }
  lock<-file.path(salida,".ejecucion_activa")
  limpiar_lock<-function() {
    real<-normalizePath(lock,winslash="/",mustWork=TRUE)
    padre<-normalizePath(salida,winslash="/",mustWork=TRUE)
    stopifnot(identical(dirname(real),padre),basename(real)==".ejecucion_activa")
    unlink(real,recursive=TRUE)
  }
  if(dir.exists(lock)) {
    owner<-file.path(lock,"owner.rds")
    if(!file.exists(owner)) stop("Bloqueo sin propietario; consulte antes de borrarlo")
    pid<-as.integer(readRDS(owner)$pid)
    stopifnot(length(pid)==1L,!is.na(pid),pid>0L)
    proceso<-system2("tasklist.exe",c("/FI",shQuote(paste("PID eq",pid)),"/FO","CSV","/NH"),stdout=TRUE)
    if(!is.null(attr(proceso,"status")) && attr(proceso,"status")!=0L) stop("No se pudo comprobar el bloqueo")
    if(any(grepl(paste0(',"',pid,'",'),proceso,fixed=TRUE))) stop("Ya hay una ejecucion activa, PID ",pid)
    limpiar_lock()
  }
  if(!dir.create(lock,showWarnings=FALSE)) stop("No se pudo obtener el bloqueo")
  saveRDS(list(pid=Sys.getpid(),inicio=Sys.time()),file.path(lock,"owner.rds"))
  on.exit(limpiar_lock(),add=TRUE)
  con<-file(file.path(salida,"registro.txt"),open="at",encoding="UTF-8")
  sink(con,split=TRUE);on.exit({sink();close(con)},add=TRUE)
  cat("\nCAPITAL Y ATENCION: EXPLORACION POSTERIOR\nInicio: ",format(Sys.time(),tz="Europe/Budapest",usetz=TRUE),
    "\nEntradas: ",huella,"\nSin nuevas estimaciones de perfiles. H1/H2 operacionales del 11 solo en G3.\n",sep="")
  lista_bch<-list();lista_modal<-list();lista_pares<-list();lista_status<-list();lista_hip<-list();lista_estado_hip<-list()
  for(G in f$G) {
    clave<-as.character(G);m<-f$modelos[[clave]];ref<-f$referencias[[clave]]
    cat("\nG=",G,"; referencia fija: ",ref,"\n",sep="")
    out<-file.path(salida,paste0("G",G));dir.create(out,recursive=TRUE,showWarnings=FALSE)
    div<-f$division
    rex<-checkpoint(file.path(out,"EXPLORACION.rds"),list(huella=huella,G=G,parte="exploracion"),function() {
      ans<-analizar_distales_mitad(div$expl,m$z,m$classification,
        div$d[mitad=="exploracion" & estado!="activa"],G,ref,f$hipotesis[[clave]])
      ans$clasificacion<-m$classification
      ans
    })
    exportar_distales(rex,file.path(out,"exploracion"))
    act<-preparar_distais(div$expl);replicas<-list();status_boot<-list()
    for(b in seq_len(100L)) {
      rb<-checkpoint(file.path(out,"BCH_bootstrap",sprintf("replica_%03d.rds",b)),
        list(huella=huella,G=G,parte="bootstrap_BCH",b=b),function() {
          fuente<-f$bootstrap[[clave]][b]
          previo<-readRDS(fuente)
          if(!isTRUE(previo$ok) || is.null(previo$alineado$remuestra))
            stop("Falta una remuestra valida ya estimada; no se reemplaza: ",fuente)
          rem<-previo$alineado$remuestra
          ans<-calcular_bch_distal(act[rem$ids],rem$z,rem$cl)
          ans$fuente<-fuente
          ans
        })
      replicas[[b]]<-rb$valor
      status_boot[[b]]<-data.frame(G=G,remuestra=b,error=rb$erro,avisos=paste(rb$avisos,collapse=" | "))
      if(b%%10L==0L) {cat("  BCH bootstrap: ",b,"/100 (sin reestimar perfiles)\n",sep="");flush.console()}
    }
    ic<-resumir_intervalos_bch(replicas)
    data.table::fwrite(ic,file.path(out,"exploracion","BCH_INTERVALOS.csv"),na="NA")
    bch_ic<-data.table::copy(data.table::as.data.table(rex$bch$valor))
    for(v in unique(ic$metrica)) {
      parte<-data.table::as.data.table(ic[ic$metrica==v,c("grupo","ic_inf","ic_sup","n_validos")])
      data.table::setnames(parte,c("ic_inf","ic_sup","n_validos"),paste0(v,c("_ic_inf","_ic_sup","_n_validos")))
      bch_ic<-merge(bch_ic,parte,by="grupo",all.x=TRUE,sort=FALSE)
    }
    data.table::fwrite(bch_ic,file.path(out,"exploracion","BCH_PUNTOS_CON_INTERVALOS.csv"),na="NA")
    data.table::fwrite(data.table::rbindlist(status_boot),file.path(out,"BCH_ESTADO_100_REPLICAS.csv"),na="NA")
    rco<-checkpoint(file.path(out,"MITAD_REUTILIZADA.rds"),list(huella=huella,G=G,parte="mitad_reutilizada"),function() {
      pred<-predict(m,newdata=div$X_conf)
      ans<-analizar_distales_mitad(div$conf,pred$z,pred$classification,
        div$d[mitad=="confirmacion" & estado!="activa"],G,ref,f$hipotesis[[clave]])
      ans$clasificacion<-pred$classification;ans$probabilidades<-pred$z
      ans
    })
    exportar_distales(rco,file.path(out,"mitad_reutilizada"))
    for(mitad in c("exploracion","mitad_reutilizada")) {
      r<-if(mitad=="exploracion") rex else rco
      lista_bch[[length(lista_bch)+1L]]<-data.table::as.data.table(cbind(G=G,mitad=mitad,r$bch$valor))
      lista_modal[[length(lista_modal)+1L]]<-data.table::as.data.table(cbind(G=G,mitad=mitad,r$modal))
      for(v in names(r$modelos)) {
        mo<-r$modelos[[v]]
        lista_status[[length(lista_status)+1L]]<-data.frame(G=G,mitad=mitad,modelo=v,
          estado=mo$estado,n=mo$n,referencia=ref,
          motivo=if(is.null(mo$motivo)) NA_character_ else mo$motivo,
          avisos=paste(mo$avisos,collapse=" | "))
        if(!is.null(mo$pares)) lista_pares[[length(lista_pares)+1L]]<-
          data.table::as.data.table(cbind(G=G,mitad=mitad,modelo=v,mo$pares))
        if(!is.null(mo$hipotesis) && nrow(mo$hipotesis$pares))
          lista_hip[[length(lista_hip)+1L]]<-data.table::as.data.table(cbind(G=G,mitad=mitad,modelo=v,mo$hipotesis$pares))
        if(!is.null(mo$hipotesis) && nrow(mo$hipotesis$estado))
          lista_estado_hip[[length(lista_estado_hip)+1L]]<-data.table::as.data.table(cbind(G=G,mitad=mitad,modelo=v,mo$hipotesis$estado))
      }
    }
    cat("G=",G," concluido.\n",sep="");flush.console()
  }
  bch<-data.table::rbindlist(lista_bch,fill=TRUE)
  modal<-data.table::rbindlist(lista_modal,fill=TRUE)
  pares<-data.table::rbindlist(lista_pares,fill=TRUE)
  status<-data.table::rbindlist(lista_status,fill=TRUE)
  data.table::fwrite(bch,file.path(salida,"BCH_TODOS_G.csv"),na="NA")
  data.table::fwrite(modal,file.path(salida,"REPARTO_CAPITAL_ATENCION_TODOS_G.csv"),na="NA")
  data.table::fwrite(pares,file.path(salida,"PARES_EXPLORATORIOS_TODOS_G.csv"),na="NA")
  data.table::fwrite(status,file.path(salida,"ESTADO_MODELOS.csv"),na="NA")
  data.table::fwrite(data.table::rbindlist(lista_hip,fill=TRUE),file.path(salida,"HIPOTESIS_G3.csv"),na="NA")
  data.table::fwrite(data.table::rbindlist(lista_estado_hip,fill=TRUE),file.path(salida,"ESTADO_HIPOTESIS_G3.csv"),na="NA")
  # G9: se exportan las tablas del 11 ya concluido, sin recalcularlas.
  principal9<-readRDS(f$fonte_distais_G9)
  for(mitad in c("exploracion","confirmacion")) {
    rr<-principal9[[mitad]]
    dest<-file.path(salida,"G9_REFERENCIA_SIN_REESTIMAR",mitad)
    dir.create(dest,recursive=TRUE,showWarnings=FALSE)
    for(t in c("bch","bch_presencia_todas","modal","muestra_presencia"))
      if(!is.null(rr[[t]])) data.table::fwrite(rr[[t]],file.path(dest,paste0(t,".csv")),na="NA")
    for(v in c("presencia","presencia_todas_sensibilidad","cuantia","watch")) {
      if(!is.null(rr[[v]]$pares)) data.table::fwrite(rr[[v]]$pares,file.path(dest,paste0("PARES_",v,".csv")),na="NA")
      if(!is.null(rr[[v]]$hipotesis)) data.table::fwrite(rr[[v]]$hipotesis,file.path(dest,paste0("HIPOTESIS_",v,".csv")),na="NA")
    }
  }
  stopifnot(identical(ma$firma_principal,firma_entradas()),
    identical(ma$archivos_md5,tools::md5sum(names(ma$archivos_md5))))
  guardar_atomico(list(huella=huella,fin=format(Sys.time(),tz="Europe/Budapest",usetz=TRUE),
    G=f$G,estado_modelos=status,naturaleza="exploracion posterior; reglas H1/H2 del 11 aplicadas a G3"),completo)
  writeLines(c("# Capital y atencion — resultados exploratorios", "",
    "Ejecucion terminada. Consultar ESTADO_MODELOS.csv: completar computacionalmente no implica que todos los modelos sean estimables o converjan.",
    "G=2,3,4,7,10; modelos originales de exploracion y referencia fija por G.",
    "BCH_TODOS_G.csv: puntos sin covariables. BCH_INTERVALOS.csv en cada G: 100 remuestras previas, solo exploracion.",
    "REPARTO_CAPITAL_ATENCION_TODOS_G.csv: asignacion modal, cuotas de capital/Watch con denominador explicito e incluyendo estados/ruido.",
    "PARES_EXPLORATORIOS_TODOS_G.csv: modelos modales con edad, errores por gestor; Holm por G/mitad/variable. IC Bonferroni de esa familia.",
    "Presencia principal entre certificados; todas como sensibilidad. Cuantia entre capital positivo; Watch en todos los grupos observados salvo ruido.",
    "La mitad reutilizada se clasifica por el modelo original de exploracion, no por el reajuste de la etapa 03.",
    "G3: hipotesis operacionales por las reglas del 11; H2 coincide con referencia y no se contrasta. H1/ref es una familia separada de un contraste; Holm no cambia su p.",
    "Los demas G tienen familias descriptivas; no hay control global de multiplicidad entre todos los G. No se sustituyen los resultados principales.",
    "Conservar resultados fuera de dominio BCH sin truncarlos. Revisar con GPT antes de redactar conclusiones."),
    file.path(salida,"PARA_CLAUDE_CAPITAL_ATENCION.md"))
  cat("\nCAPITAL Y ATENCION COMPLETADOS. Resultados: ",normalizePath(salida),"\n",sep="")
  print(status)
}
principal_distales()
