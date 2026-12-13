local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(!length(rutas))stop("Ejecute con source().")
  raiz <- dirname(normalizePath(tail(rutas,1L),mustWork=TRUE))
  for(f in c("configuracion_colecta.R","funciones_red.R","funciones_extraccion.R","funciones_colecta.R"))source(file.path(raiz,f),local=TRUE,encoding="UTF-8")
  recolectar(configurar_colecta(raiz),"completa")
})
