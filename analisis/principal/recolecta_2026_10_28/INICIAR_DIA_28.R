# Unico punto de inicio: busqueda nueva, piloto nuevo y recogida completa.
# No espera a medianoche ni programa tareas: ejecutelo el dia 28 en Budapest.
local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(length(rutas)) archivo <- tail(rutas,1L) else {
    arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
    if(!length(arg))stop("Ejecute este archivo con source().")
    archivo <- sub("^--file=","",arg[1L])
  }
  raiz <- dirname(normalizePath(archivo,mustWork=TRUE))
  for(f in c("configuracion_colecta.R","funciones_red.R","funciones_extraccion.R","funciones_colecta.R"))source(file.path(raiz,f),local=TRUE,encoding="UTF-8")
  cfg <- configurar_colecta(raiz)
  comprobar_colecta();crear_campana(cfg)
  carpeta <- file.path(cfg$campana,"colecta")
  dir.create(carpeta,showWarnings=FALSE)
  log <- file.path(carpeta,paste0("consola_",format(Sys.time(),"%Y%m%d_%H%M%S"),".log"))
  nivel <- sink.number();sink(log,split=TRUE)
  on.exit({while(sink.number()>nivel)sink()},add=TRUE)
  estado <- "interrumpida"
  fase <- function(x) {
    writeLines(c(paste("fase",x),paste("actualizado_utc",format(Sys.time(),tz="UTC",usetz=TRUE))),file.path(cfg$campana,"ESTADO_PREPARACION.txt"))
    cat("\nFASE:",x,"| Budapest:",format(Sys.time(),"%d/%m/%Y %H:%M:%S",tz="Europe/Budapest"),"\n");flush.console()
  }
  on.exit(fase(estado),add=TRUE)
  jsonlite::write_json(list(pid=Sys.getpid(),inicio_utc=format(Sys.time(),tz="UTC",usetz=TRUE),stdout=log,
    estado="pipeline_iniciada",entrada=normalizePath(archivo,winslash="/")),file.path(carpeta,"PROCESO.json"),auto_unbox=TRUE,pretty=TRUE)
  registro <- file.path(cfg$campana,"DECISIONES_ANTES_INICIO.rds")
  if(!file.exists(registro)) {
    projeto <- dirname(dirname(dirname(raiz)))
    adendo <- file.path(projeto,"Claude outputs","ADENDO_PLANO_2026-10-28.md")
    guardar_nuevo_rds(list(registrado_utc=format(Sys.time(),tz="UTC",usetz=TRUE),configuracion=cfg,
      firma=firma_colector(cfg),adendo_md5=tools::md5sum(adendo),entrada_md5=tools::md5sum(archivo)),registro)
  }
  if(!file.exists(file.path(cfg$campana,"universo_completo.rds"))) {
    fase("1/3 - nova busca publica");descubrir_universo(cfg)
  } else cat("Lista desta campanha ja fechada; usando apenas a lista do dia 28.\n")
  piloto <- file.path(cfg$campana,"piloto","piloto_verificado.rds")
  if(!file.exists(piloto)) {
    fase("2/3 - novo piloto tecnico de 40 carteiras");recolectar(cfg,"piloto")
  } else if(!identical(readRDS(piloto)$firma,firma_colector(cfg)))stop("Piloto de versao diferente; nao misturar extratores.")
  fase("3/3 - coleta completa, sem pausa adicional")
  recolectar(cfg,"completa")
  progresso <- readLines(file.path(carpeta,"PROGRESO.txt"),warn=FALSE)
  estado <- sub("^estado +","",grep("^estado ",progresso,value=TRUE)[1L])
  if(identical(estado,"terminada"))cat("\nCOLETA CONCLUIDA. CSV:",file.path(carpeta,"datos_nuevos.csv"),"\n") else
    cat("\nCOLETA NAO CONCLUIDA. Estado:",estado,". Capturas aceitas preservadas.\n")
  invisible(NULL)
})
