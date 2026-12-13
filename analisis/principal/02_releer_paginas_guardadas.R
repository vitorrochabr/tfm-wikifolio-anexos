# Rehace SOLO el informe de una recogida ya guardada: cero consultas web.
# Opcional: options(tfm.carpeta_02_guardada = "resultados/02_validacion_extraccion/...")
source("00_configuracion.R")
source("00_funciones.R")
source("00_validacion_web.R")
source("00_informe_validacion.R")
comprobar_paquetes(c("data.table","jsonlite","xml2"))
suppressPackageStartupMessages(library(data.table))
origen <- getOption("tfm.carpeta_02_guardada",NULL)
if(is.null(origen)) {
  candidatos <- sort(list.dirs(file.path(raiz_resultados(),"02_validacion_extraccion"),recursive=FALSE),decreasing=TRUE)
  candidatos <- candidatos[vapply(candidatos,function(p)
    file.exists(file.path(p,"muestra_validacion.csv")) &&
    file.exists(file.path(p,"estado_paginas.csv")) &&
    length(list.files(file.path(p,"paginas"),pattern="\\.(json|html)$"))>0L,logical(1))]
  if(!length(candidatos)) stop("No hay una recogida local del 02 que releer.")
  origen <- candidatos[1L]
}
cat("Origen local:",origen,"\nNo se hara ninguna peticion web.\n")
dir_salida <- iniciar_ejecucion("02_relectura_local")
informe <- generar_informe_validacion(origen,dir_salida)
.tfm_metadata$dependencias <- informe$archivos
guardar(list(origen=normalizePath(origen),lecturas=informe$lecturas),"relectura",dir_salida)
finalizar_ejecucion(dir_salida)
