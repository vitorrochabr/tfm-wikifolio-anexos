# Comprobacion de la seleccion teorica de indicadores (3.6.3 y 4.4 P2).
# Diagnostico gaussiano estandar: no reproduce el ruido uniforme del LPA.
comprobar_indicadores_clustvarsel <- function(X, G = clustvarsel_G,
    semilla = semilla_clustvarsel, tam_hc = clustvarsel_tam_hc,
    modelos = modelos_mclust, verbose = TRUE) {
  if (!is.matrix(X) || !is.numeric(X) || any(!is.finite(X)))
    stop("clustvarsel requiere la matriz numerica finita de exploracion.")
  if (is.null(colnames(X)) || !identical(colnames(X), indicadores))
    stop("clustvarsel debe recibir los cuatro indicadores fijados y en su orden.")
  if (length(G) < 1L || anyNA(G) || any(G != as.integer(G)) || any(G < 1L) ||
      anyDuplicated(G) || nrow(X) <= max(G)) stop("Rango G no valido para clustvarsel.")
  if (length(tam_hc) != 1L || !is.finite(tam_hc) || tam_hc <= max(G))
    stop("La inicializacion jerarquica debe tener mas filas que el G maximo.")
  if (any(apply(X, 2, function(x) length(unique(x)) < 2L)))
    stop("Indicador constante: no se elimina silenciosamente de clustvarsel.")
  comprobar_paquetes(c("clustvarsel", "mclust"))
  tenia_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed_anterior <- if (tenia_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  rng_anterior <- RNGkind()
  opciones_anteriores <- mclust::mclust.options()
  on.exit({
    if (!identical(mclust::mclust.options(), opciones_anteriores))
      do.call(mclust::mclust.options, opciones_anteriores)
    do.call(RNGkind, as.list(rng_anterior))
    if (tenia_seed) assign(".Random.seed", seed_anterior, envir = .GlobalEnv) else
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(semilla)
  n_hc <- min(as.integer(tam_hc), nrow(X))
  # clustvarsel 2.3.5 busca este export en parent.frame(), aun usando ::.
  # El alias local evita adjuntar paquetes o modificar su namespace.
  clvarselgrfwd <- clustvarsel::clvarselgrfwd
  inicio <- Sys.time()
  avisos <- character()
  ajuste <- withCallingHandlers(clustvarsel::clustvarsel(
    data = X, G = G, search = "greedy", direction = "forward",
    emModels1 = c("E", "V"), emModels2 = modelos,
    samp = nrow(X) > n_hc, sampsize = n_hc, hcModel = "VVV",
    allow.EEE = TRUE, forcetwo = TRUE, BIC.diff = 0, itermax = 100,
    parallel = FALSE, fit = TRUE, verbose = verbose),
    warning = function(w) avisos <<- c(avisos, conditionMessage(w)))
  fin <- Sys.time()
  if (!inherits(ajuste, "clustvarsel")) stop("Resultado inesperado de clustvarsel.")
  ix <- ajuste$subset
  if (is.null(ix)) ix <- integer(0)
  if (!is.numeric(ix) || anyNA(ix) || any(ix != as.integer(ix)) ||
      any(ix < 1L | ix > ncol(X)) || anyDuplicated(ix))
    stop("clustvarsel devolvio una seleccion no reconocida; revisar el objeto bruto.")
  seleccionadas <- colnames(X)[ix]
  descartadas <- setdiff(colnames(X), seleccionadas)
  resumen <- data.frame(indicador = colnames(X),
    seleccionado_diagnostico = colnames(X) %in% seleccionadas,
    mantener_en_lpa_principal = TRUE, stringsAsFactors = FALSE)
  pasos <- as.data.frame(ajuste$steps.info, stringsAsFactors = FALSE,
                         check.names = FALSE)
  if (!ncol(pasos)) pasos <- data.frame(paso = integer(0)) else
    pasos <- data.frame(paso = seq_len(nrow(pasos)), pasos, check.names = FALSE)
  meta <- list(mitad = "exploracion", n = nrow(X), p = ncol(X),
    indicadores_entrada = colnames(X), ids_entrada = rownames(X), G = G,
    semilla = semilla, search = "greedy", direction = "forward",
    emModels1 = c("E", "V"), emModels2 = modelos, hcUse = opciones_anteriores$hcUse, hcModel = "VVV",
    samp_inicializacion = nrow(X) > n_hc, sampsize_inicializacion = n_hc,
    subset_hc_reajuste_final = opciones_anteriores$subset,
    n_ajuste = nrow(X), allow.EEE = TRUE, forcetwo = TRUE, BIC.diff = 0,
    itermax = 100, parallel = FALSE, componente_ruido_uniforme = FALSE,
    cambia_indicadores_principales = FALSE,
    version_clustvarsel = as.character(utils::packageVersion("clustvarsel")),
    version_mclust = as.character(utils::packageVersion("mclust")),
    inicio = inicio, fin = fin, segundos = as.numeric(difftime(fin, inicio, units = "secs")),
    avisos = unique(avisos))
  listar <- function(x) if (length(x)) paste(x, collapse = ", ") else "ninguna"
  informe <- c("# Comprobacion con clustvarsel (3.6.3 y 4.4 P2)", "",
    paste("Mitad: exploracion. Carteras:", nrow(X), ". G: 1 a 8 en el plan principal."),
    paste("G ejecutado:", paste(G, collapse = ", ")), 
    paste("Variables conservadas por el diagnostico:", listar(seleccionadas)),
    paste("Variables descartadas por el diagnostico:", listar(descartadas)), "",
    "El diagnostico no modifica los cuatro indicadores fijados del LPA principal.",
    "Una discrepancia se informa y discute; no se oculta ni cambia automaticamente el modelo.",
    "Se usaron los indicadores transformados y estandarizados solo en exploracion.",
    paste("Inicializacion jerarquica de la busqueda:", n_hc, "filas; ajuste posterior:", nrow(X), "filas."),
    paste("El reajuste final del paquete conserva el limite HC de mclust:", opciones_anteriores$subset),
    "El diagnostico usa mezclas gaussianas estandar, sin el componente de ruido uniforme del LPA.",
    paste("Semilla:", semilla, "; clustvarsel:", meta$version_clustvarsel,
          "; mclust:", meta$version_mclust),
    paste("Duracion en segundos:", round(meta$segundos, 2)),
    paste("Avisos registrados:", length(meta$avisos)))
  list(objeto = ajuste, seleccionadas = seleccionadas, descartadas = descartadas,
       resumen = resumen, pasos = pasos, metadatos = meta, informe = informe)
}
