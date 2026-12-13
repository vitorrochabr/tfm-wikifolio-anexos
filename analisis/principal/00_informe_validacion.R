# Informes de los documentos ya leidos. No hace peticiones a la web.
# Solo ranking.value es una medida: ranking.type y otros codigos se excluyen.
texto_simple <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) return("")
  as.character(x)
}

normalizar_rotulo <- function(x) {
  x <- iconv(enc2utf8(x), from="UTF-8", to="ASCII//TRANSLIT", sub="")
  tolower(x)
}

extraer_rankings_cartera <- function(objeto) {
  filas <- list()
  recorrer <- function(x, ruta, grupos=character()) {
    if (!is.list(x)) return(invisible(NULL))
    # Al llegar a ranking, el contexto contiene los grupos superiores.
    if (identical(tail(strsplit(ruta,".",fixed=TRUE)[[1]],1L),"ranking") &&
        !is.null(x$label) && "value" %in% names(x)) {
      valor <- x$value
      es_num <- is.numeric(valor) && length(valor)==1L && is.finite(valor)
      filas[[length(filas)+1L]] <<- data.frame(
        ruta=paste0(ruta,".value"), etiqueta=texto_simple(x$label),
        grupo=paste(grupos[nzchar(grupos)],collapse=" | "),
        valor=if(es_num) as.numeric(valor) else NA_real_,
        estado=if(is.null(valor)) "sin_valor" else if(es_num) "numerico" else "tipo_no_numerico",
        stringsAsFactors=FALSE)
      return(invisible(NULL))
    }
    grupo <- texto_simple(x$label)
    if(nzchar(grupo)) grupos <- c(grupos,grupo)
    nombres <- names(x)
    if(is.null(nombres)) nombres <- paste0("[",seq_along(x),"]")
    for(i in seq_along(x)) recorrer(x[[i]],paste0(ruta,".",nombres[i]),grupos)
    invisible(NULL)
  }
  raiz <- objeto$props$pageProps$data$keyFigures
  recorrer(raiz,"props.pageProps.data.keyFigures")
  if(!length(filas)) return(data.table::data.table(ruta=character(),etiqueta=character(),
    grupo=character(),valor=numeric(),estado=character(),variable=character(),
    horizonte=character(),unidad=character(),principal=logical()))
  r <- data.table::as.data.table(do.call(rbind,filas))
  lab <- normalizar_rotulo(r$etiqueta)
  contexto <- normalizar_rotulo(paste(r$etiqueta,r$grupo))
  r[, variable := NA_character_]
  r[grepl("performance|rendimiento",lab), variable := "P"]
  r[grepl("volatil",lab), variable := "V"]
  r[grepl("maximaler verlust|maximum loss|perdida maxima|drawdown",lab), variable := "Drawdown"]
  r[grepl("^beta.*s[^a-z0-9]*p *500",lab), variable := "BetaSP"]
  r[grepl("sharpe",lab), variable := "Sharpe"]
  r[grepl("sortino",lab), variable := "Sortino"]
  r[grepl("rendite/risiko|return/risk|rentabilidad/riesgo",lab), variable := "RetRisk"]
  r[grepl("watchlist",lab), variable := "Watch"]
  r[grepl("investiertes kapital|invested capital|capital invertido",lab), variable := "Capital"]
  horizonte <- rep("no_especificado",nrow(r))
  for(anios in c(1,3,5,10)) {
    hit <- grepl(paste0("\\b",anios," *(jahre?|years?|anos?|j)\\b"),contexto,perl=TRUE)
    horizonte[hit] <- paste0(anios,"y")
  }
  horizonte[grepl("\\bmax\\b",contexto,perl=TRUE)] <- "Max"
  horizonte[r$variable %in% c("Capital","Watch")] <- "actual"
  r[, horizonte := horizonte]
  r[, unidad := ifelse(variable %in% c("P","V","Drawdown"),"fraccion (0.01 = 1%)",
                  ifelse(variable=="Capital","EUR (comprobar moneda de la pagina)",
                  ifelse(variable=="Watch","recuento","cociente")))]
  # topKpis repite cifras y contiene horizontes abreviados: se conserva en
  # el detalle, pero la tabla principal usa las secciones completas.
  r[, principal := !grepl(".topKpis.",ruta,fixed=TRUE)]
  r
}

generar_informe_validacion <- function(origen, salida, estados=NULL) {
  muestra <- data.table::fread(file.path(origen,"muestra_validacion.csv"),encoding="UTF-8")
  if(is.null(estados)) estados <- data.table::fread(file.path(origen,"estado_paginas.csv"),encoding="UTF-8")
  dir.create(salida,recursive=TRUE,showWarnings=FALSE)
  tablas <- list(); archivos <- character(); lecturas <- list()
  for(id in muestra$id) {
    json <- file.path(origen,"paginas",paste0(id,".json"))
    html <- file.path(origen,"paginas",paste0(id,".html"))
    p <- if(file.exists(json)) json else html
    if(!file.exists(p)) { lecturas[[id]] <- data.table::data.table(id=id,estado="archivo_ausente"); next }
    archivos <- c(archivos,p)
    texto <- paste(readLines(p,encoding="UTF-8",warn=FALSE),collapse="\n")
    rr <- leer_documento_cartera(texto,es_json=grepl("\\.json$",p))
    # Tambien comprobar el simbolo incorporado en el JSON nativo.
    simbolo <- if(rr$estado=="ok") texto_simple(rr$objeto$props$pageProps$data$wikifolio$symbol) else ""
    if(rr$estado=="ok" && nzchar(simbolo) && toupper(simbolo)!=toupper(id)) rr$estado <- "id_no_coincide"
    if(rr$estado=="ok" && !is.null(rr$symbol_documento) && toupper(rr$symbol_documento)!=toupper(id)) rr$estado <- "id_no_coincide"
    lecturas[[id]] <- data.table::data.table(id=id,estado=rr$estado)
    if(rr$estado!="ok") next
    r <- extraer_rankings_cartera(rr$objeto)
    if(nrow(r)) { r[, id := id]; tablas[[id]] <- r }
  }
  lecturas <- data.table::rbindlist(lecturas)
  data.table::fwrite(lecturas,file.path(salida,"lectura_documentos.csv"))
  if(length(tablas)) detalle <- data.table::rbindlist(tablas) else detalle <- data.table::data.table()
  data.table::fwrite(detalle,file.path(salida,"metricas_json.csv"))
  origen_abs <- normalizePath(origen,winslash="/",mustWork=TRUE)
  informe <- c("# Informe legible de la validacion de extraccion", "",
    paste("Documentos de origen:",origen_abs),
    paste("Seleccionadas:",nrow(muestra),"; JSON leidos correctamente:",sum(lecturas$estado=="ok")),
    "", "La lectura de JSON y la validacion semantica son pasos distintos. Las cifras siguientes pertenecen a la consulta de validacion; no sustituyen valores de la base configurada. Comparar valores_base_configurada.csv y valores_actuales.csv teniendo en cuenta ambas fechas.", "")
  if(nrow(detalle)) {
    sel <- detalle[principal==TRUE & !is.na(variable)]
    dic <- sel[,.(n_documentos=data.table::uniqueN(id),n_con_valor=sum(is.finite(valor)),
                   ejemplo=if(any(is.finite(valor))) valor[which(is.finite(valor))[1]] else NA_real_),
                by=.(variable,horizonte,etiqueta,grupo,ruta,unidad)]
    data.table::setorder(dic,variable,horizonte,ruta)
    data.table::fwrite(dic,file.path(salida,"diccionario_campos.csv"))
    valores <- sel[,.(id,variable,horizonte,etiqueta,grupo,valor,estado,ruta,unidad)]
    data.table::fwrite(valores,file.path(salida,"valores_actuales.csv"))
    informe <- c(informe,"## Campos identificados", "",
      "| Variable | Horizonte del sitio | Con valor / documentos | Ejemplo bruto |", "|---|---|---|---|")
    for(i in seq_len(nrow(dic))) informe <- c(informe,sprintf("| %s | %s | %d / %d | %s |",
      dic$variable[i],dic$horizonte[i],dic$n_con_valor[i],dic$n_documentos[i],
      ifelse(is.na(dic$ejemplo[i]),"NA",format(dic$ejemplo[i],digits=10,trim=TRUE))))
    informe <- c(informe,"","P, V y Drawdown estan en fraccion: 0.01 equivale a 1%. El beta es un cociente y Watch un recuento. Los codigos ranking.type no son mediciones y no entran en estas tablas.","",
      "## Comprobacion de horizontes y unidades", "",
      "La recolecta de octubre identifica metricas por UUID, seccion y horizonte. Para el LPA se comprueban P_3y, V_3y, Drawdown_3y y BetaSP_3y; la perdida que define el estado de perdida extrema es Drawdown_Max, separada del indicador.","",
      "Sharpe, Sortino y Return/Risk tambien aparecen en varios grupos temporales. Comparar el periodo elegido, no la primera etiqueta de la pagina.","",
      "La validacion visual de los campos y unidades sigue siendo necesaria. No reemplazar cifras del snapshot por valores posteriores ni confundir diferencias temporales con errores de extraccion.")
    cat("\nCampos del informe (sin codigos internos ni tablas truncadas):\n")
    print(dic[,.(variable,horizonte,n_con_valor,n_documentos,ejemplo)],nrows=nrow(dic))
  } else informe <- c(informe,"No se identifico la estructura de metricas esperada. No declarar los indicadores validados.")
  # La busqueda de notacion cientifica sobre numeros reales no valida la
  # regex del scraper antiguo si no aparece ningun caso en estas paginas.
  nc <- file.path(origen,"notacion_cientifica.csv")
  if(file.exists(nc)) {
    not <- data.table::fread(nc)
    informe <- c(informe,"","## Notacion cientifica", "",
      paste("Numeros cientificos encontrados en los documentos:",sum(not$n_cientificos,na.rm=TRUE)),
      "La ausencia de casos no acredita la regex antigua. El parser JSON actual se prueba tambien con ejemplos artificiales que contienen exponentes.")
  }
  informe <- c(informe,"","## Cierre de la validacion", "",
    "Estado: lectura tecnica documentada; revision visual de campos, horizontes y unidades pendiente. No se declara concluida la validacion integral.",
    "Las discrepancias entre cifras de la base configurada y de esta consulta no se clasifican automaticamente como errores: pueden corresponder a momentos distintos.")
  writeLines(enc2utf8(informe),file.path(salida,"INFORME_VALIDACION.md"),useBytes=TRUE)
  insumos <- unique(c(file.path(origen,c("muestra_validacion.csv","estado_paginas.csv")),archivos))
  data.table::fwrite(data.table::data.table(archivo=insumos,md5=unname(tools::md5sum(insumos))),file.path(salida,"procedencia_documentos.csv"))
  cat("\nInforme:",normalizePath(file.path(salida,"INFORME_VALIDACION.md"),winslash="/"),"\n")
  cat("Lectura tecnica completada; revision visual de campos, horizontes y unidades pendiente.\n")
  invisible(list(detalle=detalle,lecturas=lecturas,archivos=insumos))
}
