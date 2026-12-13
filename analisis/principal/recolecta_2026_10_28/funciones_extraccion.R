escalar_texto <- function(x) if(is.null(x)||length(x)!=1L||is.na(x))NA_character_ else as.character(x)
escalar_numero <- function(x) if(is.numeric(x)&&length(x)==1L&&is.finite(x))as.numeric(x) else NA_real_
escalar_logico <- function(x) if(is.logical(x)&&length(x)==1L&&!is.na(x))x else NA

rankings_con_id <- function(k) {
  resultado <- list()
  recorrer <- function(x,ruta,contexto=character()) {
    if(!is.list(x)) return(invisible(NULL))
    if(!is.null(x[["ranking",exact=TRUE]])) {
      r <- x[["ranking",exact=TRUE]]
      if(!is.null(r$id)) resultado[[length(resultado)+1L]] <<- data.frame(
        Metric_ID=escalar_texto(r$id),valor=escalar_numero(r$value),
        estado=if(is.null(r$value))"nulo" else if(is.numeric(r$value)&&length(r$value)==1L&&is.finite(r$value))"numerico" else "tipo_invalido",
        ruta=paste0(ruta,".ranking.value"),etiqueta=escalar_texto(r$label),grupo=paste(contexto,collapse=" | "),
        stringsAsFactors=FALSE)
      return(invisible(NULL))
    }
    if(!is.null(x$label)) contexto <- c(contexto,as.character(x$label))
    nn <- names(x);if(is.null(nn)) nn <- paste0("[",seq_along(x),"]")
    for(i in seq_along(x)) recorrer(x[[i]],paste0(ruta,".",nn[i]),contexto)
  }
  for(nm in c("kpis","otherKeyRiskIndicators","beta")) recorrer(k[[nm]],paste0("props.pageProps.data.keyFigures.",nm))
  if(length(resultado)) data.table::rbindlist(resultado) else data.table::data.table(Metric_ID=character(),valor=numeric(),estado=character(),ruta=character(),etiqueta=character(),grupo=character())
}

extraer_ficha <- function(objeto,cfg,symbol,meta_busqueda=NULL,utc=NA_character_) {
  d <- objeto$props$pageProps$data
  if(!is.list(d)||!is.list(d$wikifolio)) stop("El JSON no contiene una cartera.")
  w <- d$wikifolio;k <- d$keyFigures;t <- d$trader
  if(!identical(toupper(escalar_texto(w$symbol)),toupper(symbol))) stop("El simbolo incorporado no coincide con el solicitado.")
  whitelist <- data.table::fread(file.path(cfg$raiz,"campos_metricas.csv"),encoding="UTF-8")
  r <- rankings_con_id(k)
  traza <- vector("list",nrow(whitelist));valores <- list()
  for(i in seq_len(nrow(whitelist))) {
    esp <- whitelist[i];hit <- r[Metric_ID==esp$Metric_ID]
    if(nrow(hit)>1L) stop("Campo duplicado para un mismo ID: ",esp$Columna)
    if(nrow(hit) && !startsWith(hit$ruta,paste0("props.pageProps.data.keyFigures.",esp$Contenedor,"."))) stop("El campo cambio de seccion: ",esp$Columna)
    if(nrow(hit)) {
      ctx <- tolower(iconv(enc2utf8(paste(hit$etiqueta,hit$grupo)),from="UTF-8",to="ASCII//TRANSLIT",sub=""))
      patron <- if(esp$Horizonte=="Max")"\\bmax\\b" else paste0("\\b",sub("y$","",esp$Horizonte)," *(jahre?|years?|anos?)\\b")
      if(!grepl(patron,ctx,perl=TRUE))stop("El horizonte del campo no coincide con la whitelist: ",esp$Columna)
      if(hit$estado=="tipo_invalido")stop("Tipo numerico inesperado en: ",esp$Columna)
    }
    valores[[esp$Columna]] <- if(nrow(hit))hit$valor else NA_real_
    traza[[i]] <- data.frame(Columna=esp$Columna,Metric_ID=esp$Metric_ID,Horizonte=esp$Horizonte,
      estado=if(nrow(hit))hit$estado else "campo_ausente",ruta=if(nrow(hit))hit$ruta else NA_character_,
      etiqueta=if(nrow(hit))hit$etiqueta else NA_character_,grupo=if(nrow(hit))hit$grupo else NA_character_,stringsAsFactors=FALSE)
  }
  traza <- data.table::rbindlist(traza)
  if(!any(traza$estado!="campo_ausente")) stop("No se reconoce ninguno de los campos permitidos; revisar el formato antes de continuar.")
  get_meta <- function(nm) if(is.null(meta_busqueda)||!nm %in% names(meta_busqueda))NA else meta_busqueda[[nm]][1L]
  creacion <- escalar_texto(d$masterData$creationDate$value)
  fecha <- as.Date(substr(creacion,1,10),format="%Y-%m-%d")
  ids_tags <- if(is.null(d$tagsData))NULL else unlist(lapply(d$tagsData,function(a)
    if(is.list(a)) vapply(a,function(v)if(is.list(v))escalar_texto(v$urlIdentifier) else NA_character_,character(1)) else NULL),use.names=FALSE)
  tag <- function(id) if(is.null(d$tagsData))NA else id %in% ids_tags
  certs <- d$certificates
  isin <- if(is.list(certs))vapply(certs,function(x)escalar_texto(x$isin),character(1)) else character()
  valido <- !is.na(isin) & grepl("^[A-Z]{2}[A-Z0-9]{9}[0-9]$",isin)
  visibles <- if(length(certs))vapply(certs,function(x)!isTRUE(x$isHidden),logical(1)) else logical()
  primarios <- if(length(certs))vapply(certs,function(x)isTRUE(x$isPrimary),logical(1)) else logical()
  ix <- which(valido & visibles & primarios)
  if(length(ix)!=1L) ix <- which(valido & visibles)
  prim <- if(length(ix)==1L)certs[[ix]] else NULL
  # La posicion no es ranking.value: este ultimo es el score de la plataforma.
  puntuacion <- list()
  for(g in k$kpis) for(x in g$rankings) if(identical(x$ranking$id,"d061e372-4230-4745-811d-f0ee0436da0a")) puntuacion[[length(puntuacion)+1L]] <- x$ranking
  rk <- if(length(puntuacion)==1L)puntuacion[[1L]] else NULL
  core <- c("P_3y","V_3y","Drawdown_3y","BetaSP_3y")
  registro <- c(list(Symbol=toupper(symbol),Criacao=creacion,Trader_ID=escalar_texto(t$id),Trader=escalar_texto(t$nickName),
    Wikifolio_ID=escalar_texto(w$id),Titulo=escalar_texto(w$shortDescription),
    Fecha_Captura_UTC=utc,Fecha_Corte_Elegibilidad=as.character(cfg$fecha_corte),
    Elegible_Fecha=if(is.na(fecha))NA else fecha<=cfg$fecha_creacion_max,
    Edad_Corte=as.numeric(cfg$fecha_corte-fecha)/365.25,
    Status_Codigo=escalar_numero(w$status),Moneda=escalar_texto(w$currency),
    Moneda_Capital=escalar_texto(d$currentDisplayCurrency),Cambio_Display_API=escalar_numero(d$simplifiedExchangeRate),
    Capital=escalar_numero(k$totalInvestments$ranking$value)),valores,
    list(Drawdown=valores$Drawdown_3y,BetaSP=valores$BetaSP_3y,
    Sharpe=valores$Sharpe_3y,Sortino=valores$Sortino_3y,RetRisk=valores$RetRisk_3y,
    Alpha=NA_real_,Watch=NA_real_,
    Certificado_ConISIN=if(is.null(certs))NA else any(valido),
    Certificado_Visible=if(is.null(certs))NA else any(valido & visibles),
    N_Certificados_ConISIN=sum(valido),ISIN_Principal=escalar_texto(prim$isin),
    Fecha_Emision_Principal=escalar_texto(prim$emissionDate),
    Certificado_IsLicensed=escalar_logico(prim$isLicensed),
    Investible_busqueda=as.logical(get_meta("Investible_busqueda")),
    RealMoney_Tag=tag("real-money"),
    # La lista de tags de la busqueda no es un inventario completo de sellos.
    # Solo una presencia positiva es informativa; ausencia no significa FALSE.
    RealMoney_busqueda=if(isTRUE(as.logical(get_meta("RealMoney_busqueda"))))TRUE else NA,
    Ranking_Puesto=escalar_numero(rk$place),Ranking_Score=escalar_numero(rk$value),
    Permite_Apalancados=escalar_logico(w$containsLeverageProducts),
    Tag_Dachwikifolio=tag("super-wikifolio"),
    Tag_Fundamental=tag("fundamental"),Tag_Tecnico=tag("techanal"),
    Comision_Performance=escalar_numero(w$performanceFee),DailyFee_API=escalar_numero(w$dailyFee),
    Trader_Legitimado=escalar_logico(t$isLegitimized),Trader_Eliminado=escalar_logico(t$isDeleted),
    Trader_SelfRegulatedAssetManager=escalar_logico(t$isSelfRegulatedAssetManager),
    Trader_Ultimo_Login=escalar_texto(t$lastLogin),
    Tags_Disponibles=!is.null(d$tagsData),Tags=if(is.null(d$tagsData))NA_character_ else paste(sort(unique(ids_tags)),collapse=";"),
    En_busqueda_actual=as.logical(get_meta("En_busqueda_actual")),En_lista_anterior=as.logical(get_meta("En_lista_anterior")),
    Fecha_busqueda_UTC=as.character(get_meta("Fecha_busqueda_UTC")),
    N_campos_3y_presentes=sum(traza$Columna %in% core & traza$estado!="campo_ausente"),
    N_valores_3y_finitos=sum(vapply(valores[core],is.finite,logical(1)))))
  watch <- list()
  for(g in k$kpis) for(x in g$rankings) if(identical(x$ranking$id,"1eab2ab3-1550-4db9-b620-6b7678dd3662"))watch[[length(watch)+1L]]<-x$ranking
  if(length(watch)==1L)registro$Watch <- escalar_numero(watch[[1L]]$value)
  registro$Estado_Extraccion <- if(registro$N_campos_3y_presentes<4L)"faltan_campos" else "ok"
  list(registro=as.data.frame(registro,stringsAsFactors=FALSE),traza=traza)
}

leer_cartera_html <- function(texto) {
  doc <- xml2::read_html(texto,options=c("RECOVER","NOERROR","NONET"))
  nodo <- xml2::xml_find_first(doc,"//script[@id='__NEXT_DATA__']")
  if(inherits(nodo,"xml_missing")) stop("La pagina no contiene __NEXT_DATA__; no se cuentan datos como recogidos.")
  json <- xml2::xml_text(nodo)
  obj <- jsonlite::fromJSON(json,simplifyVector=FALSE)
  list(json=json,objeto=obj)
}
