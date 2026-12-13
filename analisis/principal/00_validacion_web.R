# Funciones para clasificar HTML y leer JSON, sin hacer peticiones.
aplanar_json <- function(x, ruta = "", contexto = "") {
  vacio <- function() data.frame(ruta=character(), valor=character(), tipo=character(), etiqueta=character())
  if (is.null(x)) return(vacio())
  if (is.list(x)) {
    nombres <- names(x)
    if (is.null(nombres)) nombres <- paste0("[",seq_along(x),"]")
    cc <- intersect(names(x),c("label","name","title","period","timeframe","horizon"))
    et <- unlist(lapply(x[cc],function(v) if(is.atomic(v)&&length(v)==1L) as.character(v) else NULL),use.names=FALSE)
    contexto <- paste(c(contexto,et[nzchar(et)]),collapse=" | ")
    filas <- lapply(seq_along(x),function(i) aplanar_json(x[[i]],
      if(!nzchar(ruta)) nombres[i] else paste0(ruta,".",nombres[i]),contexto))
    if(!length(filas)) return(vacio())
    return(do.call(rbind,filas))
  }
  if(length(x)>1L) return(aplanar_json(as.list(x),ruta,contexto))
  if(!length(x)) return(vacio())
  data.frame(ruta=ruta,valor=as.character(x),tipo=if(is.numeric(x)) "numeric" else
    if(is.logical(x)) "logical" else "character",etiqueta=contexto,stringsAsFactors=FALSE)
}

leer_documento_cartera <- function(contenido,codigo_http=200L,es_json=FALSE) {
  fallo <- function(estado,detalle,titulo="") list(estado=estado,detalle=detalle,titulo=titulo,json=NULL,objeto=NULL)
  if(codigo_http %in% c(401L,403L,429L)) return(fallo("bloqueado",paste("HTTP",codigo_http)))
  if(codigo_http!=200L) return(fallo("http_error",paste("HTTP",codigo_http)))
  titulo <- ""
  if(es_json) json_txt <- contenido else {
    doc <- tryCatch(xml2::read_html(contenido,options=c("RECOVER","NOERROR","NONET")),error=function(e) NULL)
    if(is.null(doc)) return(fallo("html_invalido","No se pudo leer el HTML."))
    titulo <- trimws(xml2::xml_text(xml2::xml_find_first(doc,"//title")))
    encabezado <- paste(titulo,xml2::xml_text(xml2::xml_find_all(doc,"//h1")))
    if(any(grepl("request rejected|access denied|just a moment|checking your browser|verify.*human|captcha",
                 encabezado,ignore.case=TRUE))) return(fallo("bloqueado","El servidor devolvio una pantalla de bloqueo, no una cartera.",titulo))
    nodo <- xml2::xml_find_first(doc,"//script[@id='__NEXT_DATA__']")
    if(inherits(nodo,"xml_missing")) return(fallo(
      if(grepl("__next_f",contenido,fixed=TRUE)) "formato_no_compatible" else "sin_datos_estructurados",
      "El HTML no contiene el JSON esperado; no se validaron metricas.",titulo))
    json_txt <- xml2::xml_text(nodo)
  }
  objeto <- tryCatch(jsonlite::fromJSON(json_txt,simplifyVector=FALSE),error=function(e) NULL)
  if(is.null(objeto)) return(fallo("json_invalido","No se obtuvo JSON valido.",titulo))
  symbol_documento <- if(is.list(objeto)&&is.character(objeto$symbol)&&length(objeto$symbol)==1L) objeto$symbol else NULL
  if(is.list(objeto)&&!is.null(objeto$next_data)) objeto <- objeto$next_data
  if(is.null(symbol_documento) && is.list(objeto)) {
    nativo <- objeto$props$pageProps$data$wikifolio$symbol
    if(is.character(nativo) && length(nativo)==1L) symbol_documento <- nativo
  }
  list(estado="ok",detalle="JSON leido correctamente.",titulo=titulo,json=json_txt,objeto=objeto,symbol_documento=symbol_documento)
}

numeros_cientificos_json <- function(texto) {
  patron <- "(?<=[\\[:,])\\s*-?[0-9]+(?:\\.[0-9]+)?[eE][-+]?[0-9]+(?=\\s*[,}\\]])"
  trimws(regmatches(texto,gregexpr(patron,texto,perl=TRUE))[[1L]])
}
