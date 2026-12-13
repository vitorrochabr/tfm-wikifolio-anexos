# Valida campos/horizontes y lectura del JSON de la base configurada.
source("00_configuracion.R"); source("00_funciones.R")
source("00_validacion_web.R")
source("00_informe_validacion.R")
comprobar_paquetes(c("data.table","jsonlite","httr","xml2"))
suppressPackageStartupMessages(library(data.table))
dir_salida <- iniciar_ejecucion("02_validacion_extraccion")
dir_paginas <- file.path(dir_salida,"paginas")
dir.create(dir_paginas)
d <- ultimo_resultado("01_auditoria_datos","datos_clasificados.rds")

titulo("Seleccion de la muestra")
set.seed(semilla_validacion)
azar <- sample(d$id,min(n_validacion_azar,nrow(d)))
act <- d[estado == "activa"]
act <- act[complete.cases(act[,indicadores,with=FALSE])]
if(nrow(act)) {
  z <- scale(act[,indicadores,with=FALSE]); z[!is.finite(z)] <- 0
  extremidad <- apply(abs(z),1,max)
  extremas <- head(setdiff(act$id[order(-extremidad)],azar),n_validacion_extremas)
} else extremas <- character(0)
muestra <- data.table(id=c(azar,extremas),
  tipo=c(rep("azar",length(azar)),rep("extrema",length(extremas))))
guardar_tabla(muestra,"muestra_validacion",dir_salida)
print(muestra)
if(!modo_validacion %in% c("web","archivos")) stop("modo_validacion debe ser web o archivos.")
campos <- list(); notacion <- list(); estados <- list(); n_bloqueos <- 0L

for(i in seq_len(nrow(muestra))) {
  sym <- muestra$id[i]
  url <- sprintf(url_plantilla,if(url_en_minusculas) tolower(sym) else sym)
  contenido <- NULL; codigo <- 200L; es_json <- FALSE; origen <- url
  if(modo_validacion=="archivos") {
    candidatos <- file.path(carpeta_validacion_manual,
      paste0(rep(c(sym,tolower(sym)),each=2),c(".json",".html")))
    candidatos <- candidatos[file.exists(candidatos)]
    if(length(candidatos)) {
      origen <- candidatos[1L]
      contenido <- paste(readLines(origen,encoding="UTF-8",warn=FALSE),collapse="\n")
      es_json <- grepl("\\.json$",origen,ignore.case=TRUE)
    }
  } else {
    respuesta <- tryCatch(httr::GET(url,
      httr::user_agent("TFM academic field validation"),httr::timeout(30)),
      error=function(e) {cat(sym,":",conditionMessage(e),"\n");NULL})
    if(!is.null(respuesta)) {
      codigo <- httr::status_code(respuesta)
      contenido <- httr::content(respuesta,as="text",encoding="UTF-8")
    }
  }
  if(is.null(contenido)) {
    rr <- list(estado=if(modo_validacion=="archivos") "archivo_ausente" else "conexion_error",
               detalle="No se obtuvo un documento.",titulo="")
  } else {
    rr <- leer_documento_cartera(contenido,codigo,es_json)
    if(rr$estado=="ok" && !is.null(rr$symbol_documento) &&
       toupper(rr$symbol_documento)!=toupper(sym)) {
      rr$estado <- "id_no_coincide"
      rr$detalle <- "El simbolo guardado en el JSON no coincide con el archivo seleccionado."
    }
    extension <- if(es_json) ".json" else ".html"
    con <- file(file.path(dir_paginas,paste0(sym,extension)),"wb")
    writeLines(enc2utf8(contenido),con,useBytes=TRUE);close(con)
  }
  estados[[i]] <- data.table(id=sym,tipo=muestra$tipo[i],estado=rr$estado,
    detalle=rr$detalle,titulo=rr$titulo,origen=origen,http=codigo)
  cat(sym,":",rr$estado,"-",rr$detalle,"\n")
  if(rr$estado=="ok") {
    con <- file(file.path(dir_paginas,paste0(sym,".json")),"wb")
    writeLines(enc2utf8(rr$json),con,useBytes=TRUE);close(con)
    f <- aplanar_json(rr$objeto)
    if(nrow(f)) campos[[sym]] <- data.table(id=sym,f)
    cientificos <- numeros_cientificos_json(rr$json)
    notacion[[sym]] <- data.table(id=sym,n_cientificos=length(cientificos),
      ejemplos=paste(head(unique(cientificos),5),collapse=" "))
  }
  if(rr$estado=="bloqueado" && modo_validacion=="web") {
    n_bloqueos <- n_bloqueos+1L
    if(n_bloqueos>=max_bloqueos_validacion) {
      cat("Se detienen las peticiones ante el bloqueo. No se intentara eludirlo.\n");break
    }
  }
  if(modo_validacion=="web") Sys.sleep(pausa_segundos)
}
estados <- rbindlist(estados)
guardar_tabla(estados,"estado_paginas",dir_salida)
comp <- merge(muestra,d[,c("id","estado",indicadores,"P_1y","Watch","Capital"),with=FALSE],
              by="id",all.x=TRUE,sort=FALSE)
guardar_tabla(comp,"valores_base_configurada",dir_salida)
if(!length(campos)) stop(
  "No se extrajo ningun JSON de cartera. Revise estado_paginas.csv. ",
  "HTTP 200 no garantiza una cartera valida. Puede guardar HTML/JSON desde el navegador ",
  "en datos/validacion_manual y usar modo_validacion <- 'archivos'.",call.=FALSE)
campos <- rbindlist(campos); notacion <- rbindlist(notacion)
guardar_tabla(campos,"campos_json",dir_salida)
guardar_tabla(notacion,"notacion_cientifica",dir_salida)
titulo("Documentos con JSON valido")
print(estados[,.N,by=estado]);print(notacion)
cat("JSON validos:",sum(estados$estado=="ok"),"de",nrow(muestra),"carteras seleccionadas.\n")
generar_informe_validacion(dir_salida,dir_salida,estados)
cat("\nSe documenta la lectura actual. La validacion semantica y de horizontes se completa por separado.\n")
if(sum(estados$estado=="ok")<nrow(muestra)) cat("Validacion parcial: faltan documentos. No declararla completada.\n")
finalizar_ejecucion(dir_salida)
