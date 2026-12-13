# Entrada para RStudio y Rscript. No carga ni modifica la base de julio.
local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(length(rutas)) archivo <- tail(rutas,1L) else {
    arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
    if(!length(arg))stop("No se encuentra la ubicacion del colector.")
    archivo <- sub("^--file=","",arg[1L])
  }
  if(.Platform$OS.type=="windows" && !isTRUE(l10n_info()[["UTF-8"]])) try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE)
  raiz <- dirname(normalizePath(archivo,mustWork=TRUE))
  for(f in c("configuracion_colecta.R","funciones_red.R","funciones_extraccion.R","funciones_colecta.R")) source(file.path(raiz,f),local=TRUE,encoding="UTF-8")
  cfg <- configurar_colecta(raiz)
  accion <- getOption("tfm.accion_colecta",NULL)
  if(is.null(accion)) {
    args <- commandArgs(TRUE)
    accion <- if(length(args))args[1L] else "piloto"
  }
  if(accion=="busqueda") descubrir_universo(cfg) else
    if(accion %in% c("piloto","completa")) recolectar(cfg,accion) else
    if(accion=="exportar") {
      carpeta <- file.path(cfg$campana,"colecta")
      if(dir.exists(file.path(carpeta,"ejecucion.lock")))stop("Espere a la parada antes de reconstruir el CSV.")
      exportar_cache(carpeta,carpeta)
    } else
    stop("Accion desconocida. Use busqueda, piloto, completa o exportar.")
})
