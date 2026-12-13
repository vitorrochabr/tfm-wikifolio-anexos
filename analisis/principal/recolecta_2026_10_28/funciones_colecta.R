firma_colector <- function(cfg) {
  archivos <- file.path(cfg$raiz,c("configuracion_colecta.R","funciones_red.R","funciones_extraccion.R","funciones_colecta.R","campos_metricas.csv"))
  setNames(unname(tools::md5sum(archivos)),basename(archivos))
}

exportar_cache <- function(carpeta,salida) {
  archivos <- list.files(file.path(carpeta,"paginas"),pattern="\\.rds$",full.names=TRUE)
  registros <- list();fallos <- list()
  for(p in archivos) {
    x <- readRDS(p)
    if(identical(x$estado,"ok")) registros[[length(registros)+1L]] <- x$registro else
      fallos[[length(fallos)+1L]] <- data.frame(Symbol=x$symbol,estado=x$estado,http=x$http,fecha=x$utc)
  }
  dir.create(salida,recursive=TRUE,showWarnings=FALSE)
  if(length(registros)) {
    tabla <- data.table::rbindlist(registros,fill=TRUE)
    if(anyDuplicated(tabla$Symbol)) stop("IDs duplicados en la cache.")
    data.table::fwrite(tabla,file.path(salida,"datos_nuevos.csv"),bom=TRUE)
    elegibles <- tabla[Elegible_Fecha==TRUE & En_busqueda_actual==TRUE]
    data.table::fwrite(elegibles,file.path(salida,"datos_elegibles.csv"),bom=TRUE)
    writeLines(c(paste("carteras_con_JSON",nrow(tabla)),paste("elegibles_por_fecha_y_lista",nrow(elegibles)),
      paste("fecha_no_confirmada",sum(is.na(tabla$Elegible_Fecha))),
      paste("fuera_del_corte",sum(!tabla$Elegible_Fecha,na.rm=TRUE)),
      paste("sin_ID_gestor",sum(is.na(tabla$Trader_ID))),
      paste("captura_utc_inicio",min(tabla$Fecha_Captura_UTC,na.rm=TRUE)),
      paste("captura_utc_fin",max(tabla$Fecha_Captura_UTC,na.rm=TRUE))),file.path(salida,"RESUMEN_DATOS.txt"))
  } else tabla <- data.table::data.table()
  if(length(fallos)) data.table::fwrite(data.table::rbindlist(fallos,fill=TRUE),file.path(salida,"fallos.csv"),bom=TRUE)
  invisible(tabla)
}

recolectar <- function(cfg,modo=c("piloto","completa"),solicitar=consultar_publico) {
  modo <- match.arg(modo)
  comprobar_colecta();crear_campana(cfg)
  if(!file.exists(file.path(cfg$campana,"universo_completo.rds"))) stop("Ejecute primero 01_descubrir_universo.R y cierre la lista sin duplicados.")
  lista <- data.table::fread(file.path(cfg$campana,"lista_ids.csv"),encoding="UTF-8")
  # Corte transversal de la lista publica actual. La lista antigua sirve
  # para documentar cobertura, sin asumir el motivo de cada ausencia.
  universo <- lista[En_busqueda_actual==TRUE]
  if(anyDuplicated(universo$Symbol)) stop("Lista con IDs duplicados.")
  carpeta <- file.path(cfg$campana,if(modo=="piloto")"piloto" else "colecta")
  dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  if(modo=="completa") {
    aprobacion <- file.path(cfg$campana,"piloto","piloto_verificado.rds")
    if(!file.exists(aprobacion)) stop("Complete y verifique el piloto antes de la recolecta completa.")
    ap <- readRDS(aprobacion)
    if(!identical(ap$firma,firma_colector(cfg))) stop("El codigo cambio tras el piloto; verifique el piloto con la version actual.")
  }
  archivo_lista <- file.path(carpeta,"muestra.csv")
  if(file.exists(archivo_lista)) muestra <- data.table::fread(archivo_lista,encoding="UTF-8") else {
    if(modo=="piloto") {
      forzados <- intersect(c("WFDR070619","WFSTF00001","WFBORBOLET","WFYWAZERTI"),universo$Symbol)
      set.seed(cfg$semilla_piloto)
      resto <- setdiff(universo$Symbol,forzados)
      ids <- c(forzados,sample(resto,min(length(resto),cfg$n_piloto-length(forzados))))
      muestra <- universo[match(ids,Symbol)]
    } else muestra <- universo
    data.table::fwrite(muestra,archivo_lista,bom=TRUE)
  }
  firma <- firma_colector(cfg)
  contrato <- file.path(carpeta,"contrato.rds")
  if(file.exists(contrato)) {
    if(!identical(readRDS(contrato)$firma,firma)) stop("Codigo distinto del contrato de esta recolecta. No se mezclan parsers.")
  } else {
    guardar_nuevo_rds(list(firma=firma,inicio_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
      modo=modo,fecha_corte=cfg$fecha_corte,lista_md5=unname(tools::md5sum(archivo_lista))),contrato)
    destino_codigo <- file.path(carpeta,"codigo_inicial")
    dir.create(destino_codigo,showWarnings=FALSE)
    file.copy(file.path(cfg$raiz,names(firma)),destino_codigo,overwrite=FALSE)
  }
  if(!identical(readRDS(contrato)$lista_md5,unname(tools::md5sum(archivo_lista)))) stop("La muestra fue modificada durante la ronda.")
  dir.create(file.path(carpeta,"paginas"),showWarnings=FALSE)
  lock <- file.path(carpeta,"ejecucion.lock")
  if(!dir.create(lock,showWarnings=FALSE)) stop("Hay una ejecucion activa o un bloqueo de interrupcion: ",lock)
  writeLines(as.character(Sys.getpid()),file.path(lock,"PID.txt"))
  on.exit({
    if(identical(dirname(normalizePath(lock,winslash="/")),normalizePath(carpeta,winslash="/"))) unlink(lock,recursive=TRUE)
  },add=TRUE)
  previos <- list.files(file.path(carpeta,"paginas"),pattern="\\.rds$",full.names=TRUE)
  hechos <- sub("\\.rds$","",basename(previos))
  buenos <- if(length(previos))sum(vapply(previos,function(p)identical(readRDS(p)$estado,"ok"),logical(1))) else 0L
  errores <- length(previos)-buenos
  pendientes <- muestra[!Symbol %in% hechos]
  csv <- file.path(carpeta,"datos_nuevos.csv")
  if(length(previos)) exportar_cache(carpeta,carpeta)
  consecutivos <- 0L;inicio <- Sys.time();nuevas <- 0L
  estado_final <- "interrumpida"
  progreso <- function(estado) {
    lineas <- c(paste("estado",estado),paste("modo",modo),paste("objetivo",nrow(muestra)),
      paste("correctas",buenos),paste("fallos",errores),paste("restantes",nrow(muestra)-buenos-errores),
      paste("actualizado_utc",format(Sys.time(),tz="UTC",usetz=TRUE)))
    writeLines(lineas,file.path(carpeta,"PROGRESO.txt"))
  }
  on.exit(progreso(estado_final),add=TRUE)
  progreso("en_curso")
  for(i in seq_len(nrow(pendientes))) {
    if(file.exists(file.path(carpeta,"PARAR.txt"))) { estado_final <- "parada_solicitada";break }
    fila <- pendientes[i];id <- fila$Symbol
    url <- sprintf(cfg$url_cartera,tolower(id))
    resp <- solicitar(cfg,url)
    transitorio <- function(x) identical(x$estado,"error_red") || (!is.na(x$http) && x$http>=500L)
    for(intento in 1:2) {
      if(!transitorio(resp))break
      cat("Error transitorio en",id,"; nuevo intento tras",5*intento,"segundos.\n");flush.console()
      Sys.sleep(5*intento)
      resp <- solicitar(cfg,url)
    }
    if(resp$estado=="bloqueado") {
      saveRDS(resp,file.path(carpeta,"ultimo_bloqueo.rds"))
      estado_final <- "bloqueada";progreso(estado_final)
      stop("El portal rechazo el acceso; la recolecta se detuvo sin eludir el bloqueo.")
    }
    if(transitorio(resp)) {
      saveRDS(list(symbol=id,respuesta=resp),file.path(carpeta,"ultimo_error_red.rds"))
      estado_final <- "error_red";stop("Error persistente de conexion/servidor. Al reanudar se vuelve a este simbolo, sin perderlo.")
    }
    if(resp$estado=="ok") {
      parsed <- tryCatch({j<-leer_cartera_html(resp$texto);e<-extraer_ficha(j$objeto,cfg,id,fila,resp$utc);list(j=j,e=e)},error=function(e)e)
      if(inherits(parsed,"error")) {
        saveRDS(list(symbol=id,respuesta=resp,error=conditionMessage(parsed)),file.path(carpeta,"ultimo_error_formato.rds"))
        estado_final <- "error_formato";stop("Formato no reconocido en ",id,": ",conditionMessage(parsed),". No se continua con datos dudosos.")
      }
      payload <- list(estado="ok",symbol=id,url=resp$url,utc=resp$utc,http=resp$http,
        fecha_servidor=resp$fecha_servidor,segundos=resp$segundos,firma=firma,version_sitio=parsed$j$objeto$buildId,
        json_original=parsed$j$json,registro=parsed$e$registro,traza=parsed$e$traza)
      guardar_nuevo_rds(payload,file.path(carpeta,"paginas",paste0(id,".rds")))
      # La cache es la fuente de verdad. Si hay un corte entre estos dos pasos,
      # la exportacion se reconstruye desde la cache al reanudar.
      data.table::fwrite(payload$registro,csv,append=file.exists(csv),bom=!file.exists(csv))
      buenos <- buenos+1L;consecutivos <- 0L
    } else {
      guardar_nuevo_rds(list(estado=resp$estado,symbol=id,http=resp$http,utc=resp$utc,url=url),file.path(carpeta,"paginas",paste0(id,".rds")))
      errores <- errores+1L;consecutivos <- consecutivos+1L
    }
    nuevas <- nuevas+1L
    if(nuevas<=5L || nuevas %% 25L==0L) {
      trans <- as.numeric(difftime(Sys.time(),inicio,units="secs"))
      eta <- (nrow(pendientes)-i)*trans/nuevas/3600
      cat(format(Sys.time(),"%H:%M:%S"),modo,"OK",buenos,"/",nrow(muestra),"fallos",errores,
          sprintf("ETA %.1f h",eta),"\n");flush.console();progreso("en_curso")
    }
    if(consecutivos>=cfg$max_errores_consecutivos) {estado_final<-"errores_consecutivos";stop("Demasiados errores seguidos; revisar conexion/servidor antes de continuar.")}
  }
  todos <- list.files(file.path(carpeta,"paginas"),pattern="\\.rds$",full.names=TRUE)
  if(length(todos)==nrow(muestra)) estado_final <- if(errores)"terminada_con_fallos" else "terminada"
  tabla <- exportar_cache(carpeta,carpeta)
  if(modo=="piloto" && estado_final=="terminada") {
    if(any(tabla$N_campos_3y_presentes!=4L) || anyNA(tabla$Trader_ID) || anyNA(tabla$Elegible_Fecha) ||
       any(!is.na(tabla$Drawdown) & tabla$Drawdown!=tabla$Drawdown_3y) ||
       any(!is.na(tabla$BetaSP) & tabla$BetaSP!=tabla$BetaSP_3y)) {
      estado_final <- "piloto_requiere_revision";stop("Piloto incompleto: revisar campos y gestores.")
    }
    saveRDS(list(firma=firma,n=nrow(tabla),fin_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
      alcance="verificacion tecnica; no sustituye la revision visual ni una aprobacion metodologica"),
      file.path(carpeta,"piloto_verificado.rds"))
  }
  progreso(estado_final)
  cat("FIN:",estado_final,"; carpeta:",normalizePath(carpeta),"\n")
  invisible(tabla)
}
