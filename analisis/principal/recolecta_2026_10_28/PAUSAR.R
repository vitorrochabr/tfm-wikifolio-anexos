local({
  rutas <- vapply(sys.frames(),function(f)if(is.null(f$ofile))"" else as.character(f$ofile)[1L],character(1))
  rutas <- rutas[nzchar(rutas)]
  if(!length(rutas))stop("Ejecute con source().")
  raiz <- dirname(normalizePath(tail(rutas,1L),mustWork=TRUE))
  source(file.path(raiz,"configuracion_colecta.R"),local=TRUE,encoding="UTF-8")
  cfg <- configurar_colecta(raiz)
  for(modo in c("colecta","piloto")) {
    carpeta <- file.path(cfg$campana,modo)
    if(dir.exists(file.path(carpeta,"ejecucion.lock"))) {
      file.create(file.path(carpeta,"PARAR.txt"))
      cat("Parada solicitada:",modo,". Termina la peticion actual y conserva la cache.\n")
    }
  }
})
