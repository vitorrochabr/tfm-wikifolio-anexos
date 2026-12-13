local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(!length(rutas)) stop("Ejecute este archivo con source().")
  raiz <- dirname(normalizePath(tail(rutas,1L),mustWork=TRUE))
  source(file.path(raiz,"configuracion_colecta.R"),local=TRUE,encoding="UTF-8")
  source(file.path(raiz,"funciones_red.R"),local=TRUE,encoding="UTF-8")
  descubrir_universo(configurar_colecta(raiz))
})
