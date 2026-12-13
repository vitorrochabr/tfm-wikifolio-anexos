# Ejecuta cada paso en una sesion independiente, conservando sus registros.
# 02 (web/manual) y 05 (BLRT) se ejecutan aparte.
# Una salida no valida detiene la cadena y devuelve un error real.

localizar_proyecto_tfm <- function() {
  archivos <- vapply(sys.frames(), function(f) {
    if (is.null(f$ofile)) "" else as.character(f$ofile)[1L]
  }, character(1))
  archivos <- archivos[nzchar(archivos)]
  if (length(archivos)) return(dirname(normalizePath(tail(archivos, 1L), mustWork = TRUE)))
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg)) return(dirname(normalizePath(sub("^--file=", "", arg[1L]), mustWork = TRUE)))
  getwd()
}

ejecutar_tfm <- function(raiz = localizar_proyecto_tfm(),
  scripts = c("01_auditoria_datos.R", "03_division_y_transformacion.R",
              "04_lpa_exploracion.R", "06_estabilidad_bootstrap.R",
              "07_kmedias.R", "08_confirmacion.R", "09_multiverso.R",
              "10_descripcion_perfiles.R", "11_variables_distales.R",
              "12_riesgo_rentabilidad.R")) {
  anterior <- getwd()
  setwd(raiz)
  on.exit(setwd(anterior), add = TRUE)
  faltan <- scripts[!file.exists(scripts)]
  if (length(faltan)) stop("No se encontraron scripts: ", paste(faltan, collapse = ", "))
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  for (s in scripts) {
    cat(format(Sys.time(), "%H:%M:%S"), "->", s, "\n")
    ruta <- normalizePath(s, winslash = "/", mustWork = TRUE)
    expresion <- paste0(
      'if (.Platform$OS.type=="windows" && !isTRUE(l10n_info()[["UTF-8"]])) ',
      'try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE); ',
      'source(', encodeString(ruta, quote = '"'), ',encoding="UTF-8")')
    estado <- system2(rscript, c("--vanilla", "-e", shQuote(expresion)))
    if (!identical(as.integer(estado), 0L)) {
      stop("El script ", s, " termino con codigo ", estado,
           ". La cadena se detuvo; revise su registro en resultados o resultados_prueba.",
           call. = FALSE)
    }
  }
  cat(format(Sys.time(), "%H:%M:%S"), "Todos los pasos terminaron correctamente.\n")
  invisible(TRUE)
}

if (!isTRUE(getOption("tfm.solo_cargar_ejecutor", FALSE))) ejecutar_tfm()
