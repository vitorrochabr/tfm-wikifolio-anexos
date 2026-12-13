comprobar_colecta <- function() {
  p <- c("httr","jsonlite","xml2","data.table")
  faltan <- p[!vapply(p,requireNamespace,logical(1),quietly=TRUE)]
  if(length(faltan)) stop("Faltan paquetes: ",paste(faltan,collapse=", "))
}

guardar_nuevo_rds <- function(objeto,ruta) {
  dir.create(dirname(ruta),recursive=TRUE,showWarnings=FALSE)
  if(file.exists(ruta)) stop("El archivo ya existe; no se sobrescribe: ",ruta)
  tmp <- paste0(ruta,".tmp")
  saveRDS(objeto,tmp,compress="gzip")
  if(!file.rename(tmp,ruta)) stop("No se pudo cerrar el archivo: ",ruta)
  invisible(ruta)
}

crear_campana <- function(cfg) {
  dir.create(cfg$campana,recursive=TRUE,showWarnings=FALSE)
  p <- file.path(cfg$campana,"campana.rds")
  if(!file.exists(p)) guardar_nuevo_rds(list(
    creada_utc=format(Sys.time(),tz="UTC",usetz=TRUE),fecha_corte=cfg$fecha_corte,
    fecha_creacion_max=cfg$fecha_creacion_max, universo="busqueda publica actual + lista anterior, identificadas por separado",
    intervalo_minimo=cfg$intervalo_minimo, fecha_datos="ventana de recogida; cada cartera conserva su fecha UTC",
    indicadores=c("P_3y","V_3y","Drawdown_3y","BetaSP_3y")),p)
  anterior <- readRDS(p)
  if(!identical(anterior$fecha_corte,cfg$fecha_corte) || !identical(anterior$fecha_creacion_max,cfg$fecha_creacion_max)) {
    stop("Cambiar la fecha exige otra carpeta de campana; no se mezclan rondas.")
  }
  invisible(anterior)
}

consultar_publico <- function(cfg,url,body=NULL) {
  if(!startsWith(url,"https://www.wikifolio.com/")) stop("URL fuera del dominio publico autorizado.")
  comienzo <- Sys.time()
  respuesta <- tryCatch(if(is.null(body)) httr::GET(url,
    httr::user_agent(cfg$user_agent),httr::timeout(cfg$timeout)) else httr::POST(url,
    body=body,encode="json",httr::user_agent(cfg$user_agent),httr::timeout(cfg$timeout)),error=function(e)e)
  restante <- cfg$intervalo_minimo-as.numeric(difftime(Sys.time(),comienzo,units="secs"))
  if(restante>0) Sys.sleep(restante)
  if(inherits(respuesta,"error")) return(list(estado="error_red",detalle=conditionMessage(respuesta),
    http=NA_integer_,texto=NULL,url=url,utc=format(comienzo,tz="UTC",usetz=TRUE)))
  codigo <- httr::status_code(respuesta)
  texto <- httr::content(respuesta,as="text",encoding="UTF-8")
  html <- grepl("<html|<!doctype",substr(texto,1,500),ignore.case=TRUE)
  bloqueada <- codigo %in% c(401L,403L,429L)
  if(html) {
    doc <- tryCatch(xml2::read_html(texto),error=function(e)NULL)
    if(!is.null(doc)) {
      cabecera <- paste(xml2::xml_text(xml2::xml_find_all(doc,"//title|//h1")),collapse=" ")
      bloqueada <- bloqueada || grepl("request rejected|access denied|just a moment|verify.*human|captcha",cabecera,ignore.case=TRUE)
    }
  }
  list(estado=if(bloqueada)"bloqueado" else if(codigo==200L)"ok" else paste0("http_",codigo),
    http=codigo,texto=texto,url=respuesta$url,utc=format(comienzo,tz="UTC",usetz=TRUE),
    segundos=as.numeric(difftime(Sys.time(),comienzo,units="secs")),
    fecha_servidor=httr::headers(respuesta)[["date"]])
}

parametros_busca <- function(cfg,offset,min_edad=3,max_edad=15) {
  list(sortDirection=1L,sortByRankingId="1098539f-35f2-4225-b0e1-6457860bba69",
    brokersIds=list(),tagsIds=list(),
    keyFigures=list(list(id="1098539f-35f2-4225-b0e1-6457860bba69",min=min_edad,max=max_edad)),
    query="",isInvestable=FALSE,isAtInvestable=FALSE,isChInvestable=FALSE,
    leverageProductsIndication=0L,selectedFigures=list(),country=cfg$pais,
    limit=cfg$limite_busca,offset=as.integer(offset))
}

# La busqueda amplia devuelve una ventana maxima de 10.000 resultados.
# Se usan las franjas de edad admitidas por la interfaz publica, sin cambiar
# el acceso ni ignorar bloqueos. Se comprueba el total de IDs distintos.
descubrir_universo <- function(cfg) {
  comprobar_colecta();crear_campana(cfg)
  # No se mezclan paginas de listados de dias diferentes: la frontera de
  # edad cambia a medianoche aunque no cambie ninguna cartera.
  carpeta <- file.path(cfg$campana,paste0("busqueda_por_edades_",Sys.Date()));dir.create(carpeta,showWarnings=FALSE)
  lock <- file.path(cfg$campana,"busqueda.lock")
  if(!dir.create(lock,showWarnings=FALSE))stop("Hay otra busqueda o bloqueo de interrupcion: ",lock)
  on.exit({
    if(identical(dirname(normalizePath(lock,winslash="/")),normalizePath(cfg$campana,winslash="/")))unlink(lock,recursive=TRUE)
  },add=TRUE)
  resultados <- list();informes <- list()
  for(edad in 3:14) {
    offset <- 0L;total <- Inf;ids_banda <- character()
    repeat {
      archivo <- file.path(carpeta,sprintf("edad_%02d_%02d_pagina_%07d.rds",edad,edad+1L,offset))
      if(file.exists(archivo))pagina <- readRDS(archivo) else {
        body <- parametros_busca(cfg,offset,edad,edad+1L)
        resp <- consultar_publico(cfg,cfg$url_busca,body)
        if(resp$estado!="ok") {saveRDS(resp,file.path(cfg$campana,"busqueda_ultima_falla.rds"));stop("Busqueda detenida: ",resp$estado)}
        obj <- tryCatch(jsonlite::fromJSON(resp$texto,simplifyVector=FALSE),error=function(e)NULL)
        if(is.null(obj$totalResults) || (obj$totalResults>0L && !is.list(obj$results)))stop("Formato no reconocido de la busqueda.")
        if(obj$totalResults>10000L)stop("Una franja aun supera 10.000; debe subdividirse antes de continuar.")
        pagina <- list(parametros=body,respuesta=resp,datos=obj)
        guardar_nuevo_rds(pagina,archivo)
      }
      obj <- pagina$datos;total_actual <- as.integer(obj$totalResults)
      if(is.finite(total) && total_actual!=total)stop("El total cambio dentro de una franja. Revisar antes de declarar el universo completo.")
      total <- total_actual;n <- length(obj$results)
      if(n==0L && offset<total)stop("Franja con pagina vacia antes del final.")
      for(x in obj$results) {
        simbolo <- toupper(x$symbol)
        if(length(simbolo)!=1L || !grepl("^WF[A-Z0-9]+$",simbolo))stop("Simbolo invalido.")
        ids_banda <- c(ids_banda,simbolo)
        resultados[[length(resultados)+1L]] <- data.frame(Symbol=simbolo,
          Wikifolio_ID_busqueda=x$wikifolioId,
          Trader_ID_busqueda=if(is.null(x$trader$id))NA_character_ else x$trader$id,
          Trader_busqueda=if(is.null(x$trader$nickName))NA_character_ else x$trader$nickName,
          Investible_busqueda=if(is.null(x$isInvestable))NA else x$isInvestable,
          RealMoney_busqueda=if(is.null(x$tags))NA else "real-money" %in% unlist(x$tags),
          Fecha_busqueda_UTC=pagina$respuesta$utc,En_busqueda_actual=TRUE,stringsAsFactors=FALSE)
      }
      cat(format(Sys.time(),"%H:%M:%S"),"idade",edad,"-",edad+1L,":",offset+n,"/",total,"\n");flush.console()
      writeLines(c(paste("franja",edad,edad+1L),paste("listadas_franja",offset+n),paste("total_franja",total)),file.path(cfg$campana,"PROGRESO_BUSQUEDA.txt"))
      if(offset+n>=total)break
      offset <- offset+cfg$limite_busca
    }
    if(anyDuplicated(ids_banda)||length(ids_banda)!=total)stop("Franja con duplicados o recuento incompleto.")
    informes[[length(informes)+1L]] <- data.frame(edad_min=edad,edad_max=edad+1L,total=total)
  }
  actual <- data.table::rbindlist(resultados,fill=TRUE)
  duplicados_frontera <- sum(duplicated(actual$Symbol))
  actual <- unique(actual,by="Symbol")
  # Una ultima consulta amplia valida el recuento, no trata de pasar la
  # ventana maxima. Solo se solicita su primera pagina.
  fin <- consultar_publico(cfg,cfg$url_busca,parametros_busca(cfg,0L))
  if(fin$estado!="ok")stop("No se pudo verificar el total final: ",fin$estado)
  ver <- jsonlite::fromJSON(fin$texto,simplifyVector=FALSE)
  saveRDS(fin,file.path(cfg$campana,"comprobacion_total_busqueda.rds"))
  data.table::fwrite(data.table::rbindlist(informes),file.path(cfg$campana,"recuentos_franjas.csv"))
  if(is.null(ver$totalResults)||nrow(actual)!=ver$totalResults) {
    data.table::fwrite(actual,file.path(cfg$campana,"universo_busqueda_parcial.csv"))
    stop("Los IDs distintos de las franjas no coinciden con el total final. Lista conservada como parcial.")
  }
  anterior <- data.table::fread(cfg$universo_anterior,select="Symbol",encoding="UTF-8")
  actual[, En_lista_anterior := Symbol %in% anterior$Symbol]
  solo_ant <- setdiff(anterior$Symbol,actual$Symbol)
  unido <- data.table::rbindlist(list(actual,data.table::data.table(Symbol=solo_ant,
    En_busqueda_actual=FALSE,En_lista_anterior=TRUE)),fill=TRUE)
  unido[, Origen := ifelse(En_busqueda_actual & En_lista_anterior,"ambas",ifelse(En_busqueda_actual,"nueva_busqueda","solo_lista_anterior"))]
  data.table::fwrite(actual,file.path(cfg$campana,"universo_busqueda_actual.csv"),bom=TRUE)
  data.table::fwrite(unido,file.path(cfg$campana,"lista_ids.csv"),bom=TRUE)
  saveRDS(list(completa=TRUE,total_busqueda=nrow(actual),total_union=nrow(unido),
    nuevas=sum(!actual$En_lista_anterior),solo_anteriores=length(solo_ant),duplicados_frontera=duplicados_frontera,
    fecha_corte=cfg$fecha_corte,fin_utc=format(Sys.time(),tz="UTC",usetz=TRUE)),file.path(cfg$campana,"universo_completo.rds"))
  cat("UNIVERSO COMPLETO:",nrow(actual),"na busca;",nrow(unido),"na uniao; novas:",sum(!actual$En_lista_anterior),"\n")
  invisible(unido)
}
