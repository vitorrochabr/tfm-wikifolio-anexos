# Punto de entrada de los tres accesos CMD. No ejecuta etapas posteriores.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !args %in% c("1", "2", "3", "verificar")) stop("Etapa: 1, 2 o 3")
source("00_configuracion.R", encoding = "UTF-8")
source("00_funciones.R", encoding = "UTF-8")
comprobar_paquetes(c("data.table", "mclust", "clue"))
suppressPackageStartupMessages(library(mclust))
modulo <- "COMPLEMENTARES_2026-10-30/02_G4_G10"
source(file.path(modulo, "00_especificacion.R"), encoding = "UTF-8")

principal <- function() {
  manifest <- readRDS(file.path(modulo, "MANIFIESTO.rds"))
  stopifnot(identical(manifest$firma_principal, firma_entradas()),
    identical(manifest$archivos_md5, tools::md5sum(names(manifest$archivos_md5))),
    identical(manifest$version_R, as.character(getRversion())),
    identical(manifest$RNGkind, RNGkind()))
  versiones <- vapply(names(manifest$paquetes), function(x) as.character(packageVersion(x)), character(1))
  stopifnot(identical(manifest$paquetes, versiones),
    identical(manifest$mclust_options, mclust::mclust.options()))
  entrada <- file.path(modulo, "entradas_congeladas.rds")
  f <- readRDS(entrada)
  stopifnot(identical(f$especificacion, especificacion_complementaria()))
  if (identical(args, "verificar")) {
    cat("VERIFICACION APROBADA: firmas, fuentes, codigo, paquetes y parametros.\n")
    cat("Muestra exploracion:", nrow(f$X_expl), "; mitad reutilizada:", nrow(f$X_conf), "\n")
    cat("G fijados:", paste(f$especificacion$G, collapse = ", "), "; ningun ajuste ejecutado.\n")
    return(invisible(TRUE))
  }
  huella <- unname(tools::md5sum(entrada))
  salida <- file.path(modulo, "resultados")
  dir.create(salida, recursive = TRUE, showWarnings = FALSE)
  lock <- file.path(salida, ".ejecucion_activa")
  if (dir.exists(lock)) {
    owner <- file.path(lock, "owner.rds")
    if (!file.exists(owner)) stop("Bloqueo sin propietario; conserve la carpeta y consulte el error.")
    pid <- as.integer(readRDS(owner)$pid)
    if (length(pid) != 1L || is.na(pid) || pid <= 0L) stop("Propietario de bloqueo invalido")
    consulta <- system2("tasklist.exe", c("/FI", shQuote(paste("PID eq", pid)), "/FO", "CSV", "/NH"), stdout = TRUE)
    if (!is.null(attr(consulta, "status")) && attr(consulta, "status") != 0L) stop("No se pudo comprobar el proceso del bloqueo")
    activo <- any(grepl(paste0(',"', pid, '",'), consulta, fixed = TRUE))
    if (activo) stop("Ya hay una etapa ejecutandose, PID ", pid, ". No abra dos CMD a la vez.")
    # Borrar solamente el bloqueo propio, con ruta absoluta comprobada.
    base <- normalizePath(salida, winslash = "/", mustWork = TRUE)
    destino <- normalizePath(lock, winslash = "/", mustWork = TRUE)
    stopifnot(identical(dirname(destino), base), basename(destino) == ".ejecucion_activa")
    unlink(destino, recursive = TRUE)
  }
  if (!dir.create(lock, showWarnings = FALSE)) stop("No se pudo obtener el bloqueo")
  saveRDS(list(pid = Sys.getpid(), inicio = Sys.time()), file.path(lock, "owner.rds"))
  on.exit({
    base <- normalizePath(salida, winslash = "/", mustWork = TRUE)
    destino <- normalizePath(lock, winslash = "/", mustWork = TRUE)
    stopifnot(identical(dirname(destino), base), basename(destino) == ".ejecucion_activa")
    unlink(destino, recursive = TRUE)
  }, add = TRUE)
  log <- file.path(salida, sprintf("registro_etapa_%02d.txt", as.integer(args)))
  con <- file(log, open = "at", encoding = "UTF-8")
  sink(con, split = TRUE)
  on.exit({sink(); close(con)}, add = TRUE)
  cat("\n======================================================\n",
    "Inicio: ", format(Sys.time(), tz = "Europe/Budapest", usetz = TRUE), "\n",
    "EXPLORACION POSTERIOR. Referencia principal sin cambios.\n",
    "Entradas congeladas: ", huella, "\n", sep = "")
  tryCatch(ejecutar_etapa(as.integer(args), f, salida, huella),
    error = function(e) { cat("ERROR: ", conditionMessage(e), "\n", sep = ""); stop(e) })
  if (identical(args,"3")) {
    source(file.path(modulo,"consolidar.R"),encoding="UTF-8")
    consolidar_archivos()
  }
}
principal()
