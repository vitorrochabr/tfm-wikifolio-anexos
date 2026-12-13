# ==============================================================================
# 00_funciones.R
# Funciones comunes. Cada ejecución escribe en una carpeta nueva:
#   resultados/<script>/<AAAAMMDD_HHMMSS>/
# de modo que ninguna ejecución sobrescribe a otra.
# ==============================================================================

paquetes_necesarios <- c("data.table", "mclust", "MASS", "car", "sandwich",
                         "lmtest", "emmeans", "mgcv", "clue", "ggplot2",
                         "jsonlite", "httr", "xml2")

comprobar_paquetes <- function(paquetes = paquetes_necesarios) {
  faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1),
                             quietly = TRUE)]
  if (length(faltan) > 0) {
    stop("Faltan paquetes. Instálelos con:\ninstall.packages(c(",
         paste0('"', faltan, '"', collapse = ", "), "))", call. = FALSE)
  }
  invisible(TRUE)
}

# --- Carpetas y registro -------------------------------------------------------

raiz_resultados <- function() {
  definida <- Sys.getenv("TFM_RESULTADOS", "")
  if (nzchar(definida)) definida else if (isTRUE(modo_prueba)) "resultados_prueba" else "resultados"
}

firma_entradas <- function() {
  archivos <- c(sort(list.files(pattern = "^[0-9].*\\.R$", full.names = TRUE)),
                "externo/twolines_simonsohn.R", ruta_datos)
  archivos <- unique(archivos[file.exists(archivos)])
  tools::md5sum(archivos)
}

iniciar_ejecucion <- function(nombre_script) {
  marca <- gsub("\\.", "", format(Sys.time(), "%Y%m%d_%H%M%OS6"))
  dir_salida <- file.path(raiz_resultados(), nombre_script, marca)
  dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)
  file.copy("00_configuracion.R", file.path(dir_salida, "configuracion_usada.R"))
  con <- file(file.path(dir_salida, "registro.txt"), open = "wt")
  sink(con, split = TRUE)
  sink(con, type = "message")
  cat("==============================================================\n")
  cat("Script:", nombre_script, "\n")
  cat("Inicio:", format(Sys.time()), "\n")
  cat("Carpeta de salida:", normalizePath(dir_salida), "\n")
  cat("Modo de prueba:", modo_prueba, "\n")
  cat("==============================================================\n\n")
  assign(".conexion_registro", con, envir = .GlobalEnv)
  assign(".inicio_ejecucion", Sys.time(), envir = .GlobalEnv)
  assign(".tfm_error_anterior", getOption("error"), envir = .GlobalEnv)
  assign(".tfm_metadata", list(estado = "iniciada", script = nombre_script,
         modo_prueba = modo_prueba, firma = firma_entradas(), dependencias = character(0)),
         envir = .GlobalEnv)
  assign(".tfm_dir_salida", dir_salida, envir = .GlobalEnv)
  saveRDS(.tfm_metadata, file.path(dir_salida, "ejecucion.rds"))
  # Si el script se detiene por un error, el mensaje queda en el registro.
  options(error = function() {
    cat("\nERROR:", geterrmessage(), "\n")
    meta <- get(".tfm_metadata", envir = .GlobalEnv)
    meta$estado <- "fallida"
    meta$error <- geterrmessage()
    assign(".tfm_metadata", meta, envir = .GlobalEnv)
    try(saveRDS(meta, file.path(.tfm_dir_salida, "ejecucion.rds")), silent = TRUE)
    try(sink(type = "message"), silent = TRUE)
    try(sink(), silent = TRUE)
    try(close(.conexion_registro), silent = TRUE)
    options(error = .tfm_error_anterior)
    if (!interactive()) q(status = 1)
  })
  dir_salida
}

finalizar_ejecucion <- function(dir_salida) {
  cat("\n==============================================================\n")
  cat("Fin:", format(Sys.time()), "\n")
  cat("Duración:", format(round(difftime(Sys.time(), .inicio_ejecucion,
                                         units = "mins"), 1)), "\n")
  writeLines(capture.output(sessionInfo()),
             file.path(dir_salida, "sessionInfo.txt"))
  meta <- get(".tfm_metadata", envir = .GlobalEnv)
  meta$estado <- "completada"
  meta$fin <- Sys.time()
  assign(".tfm_metadata", meta, envir = .GlobalEnv)
  saveRDS(meta, file.path(dir_salida, "ejecucion.rds"))
  options(error = .tfm_error_anterior)
  sink(type = "message")
  sink()
  close(.conexion_registro)
  invisible(TRUE)
}

titulo <- function(texto) {
  cat("\n--------------------------------------------------------------\n")
  cat(texto, "\n")
  cat("--------------------------------------------------------------\n")
}

# Carpeta más reciente de un script anterior que contenga el archivo pedido.
ultimo_resultado <- function(nombre_script, archivo) {
  base <- file.path(raiz_resultados(), nombre_script)
  if (!dir.exists(base)) stop("No hay resultados de ", nombre_script,
                              ". Ejecute antes ese script.", call. = FALSE)
  carpetas <- sort(list.dirs(base, recursive = FALSE), decreasing = TRUE)
  for (cp in carpetas) {
    meta <- file.path(cp, "ejecucion.rds")
    if (!file.exists(meta)) next
    info <- readRDS(meta)
    if (!identical(info$firma, firma_entradas())) next
    if (!identical(info$estado, "completada")) {
      stop("La ultima ejecucion compatible de ", nombre_script,
           " no termino correctamente: ", cp, call. = FALSE)
    }
    ruta <- file.path(cp, archivo)
    if (file.exists(ruta)) {
      cat("Entrada:", ruta, "\n")
      if (exists(".tfm_metadata", envir = .GlobalEnv)) {
        .tfm_metadata$dependencias <<- c(.tfm_metadata$dependencias, ruta)
      }
      return(readRDS(ruta))
    }
  }
  stop("No hay una ejecucion completa compatible de ", nombre_script,
       ". Ejecute de nuevo ese paso con los datos y la configuracion actuales. Archivo: ", archivo,
       call. = FALSE)
}

guardar <- function(objeto, nombre, dir_salida) {
  saveRDS(objeto, file.path(dir_salida, paste0(nombre, ".rds")))
}

guardar_tabla <- function(tabla, nombre, dir_salida) {
  data.table::fwrite(as.data.frame(tabla),
                     file.path(dir_salida, paste0(nombre, ".csv")))
}

guardar_figura <- function(grafico, nombre, dir_salida, ancho = 8, alto = 6) {
  ggplot2::ggsave(file.path(dir_salida, paste0(nombre, ".png")), grafico,
                  width = ancho, height = alto, dpi = 300)
}

# --- Lectura de datos -------------------------------------------------------------

a_numero <- function(x) {
  if (is.numeric(x)) return(x)
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "NaN", "-", "null")] <- NA
  # Admite coma decimal y separador de miles con punto.
  con_coma <- !is.na(x) & grepl(",", x, fixed = TRUE)
  if (any(con_coma)) {
    x[con_coma] <- gsub(".", "", x[con_coma], fixed = TRUE)
    x[con_coma] <- gsub(",", ".", x[con_coma], fixed = TRUE)
  }
  suppressWarnings(as.numeric(x))
}

a_logico_metadato <- function(x, nombre) {
  if (is.logical(x)) return(x)
  t <- tolower(trimws(as.character(x)))
  ausente <- is.na(x) | t %in% c("", "na", "nan", "null")
  verdadero <- t %in% c("true", "t", "1")
  falso <- t %in% c("false", "f", "0")
  if (any(!ausente & !verdadero & !falso))
    stop("Valores logicos no reconocidos en ", nombre, ": ",
         paste(unique(t[!ausente & !verdadero & !falso]), collapse = ", "))
  out <- rep(NA, length(x))
  out[!ausente & verdadero] <- TRUE
  out[!ausente & falso] <- FALSE
  out
}

incorporar_metadatos <- function(d) {
  for (interno in names(columnas_metadatos)) {
    externo <- columnas_metadatos[[interno]]
    x <- if (externo %in% names(d)) d[[externo]] else rep(NA, nrow(d))
    x <- if (interno == "ranking_puesto") as.numeric(a_numero(x)) else a_logico_metadato(x, externo)
    data.table::set(d, j = interno, value = x)
  }
  d
}

resumir_metadatos_grupos <- function(d, grupo) {
  if (!all(c(grupo, "real_money", "ranking_puesto") %in% names(d)))
    stop("Faltan metadatos normalizados para la descripcion de grupos.")
  d[, {
    rm_ok <- !is.na(real_money)
    rk_ok <- is.finite(ranking_puesto) & ranking_puesto > 0
    list(n = .N, n_real_money_observado = sum(rm_ok),
      n_real_money_ausente = sum(!rm_ok), n_real_money = sum(real_money[rm_ok]),
      prop_real_money = if (any(rm_ok)) mean(real_money[rm_ok]) else NA_real_,
      n_ranking_observado = sum(rk_ok), n_ranking_sin_posicion = sum(!rk_ok),
      mediana_posicion_ranking = if (any(rk_ok)) as.double(median(ranking_puesto[rk_ok])) else NA_real_)
  }, by = grupo]
}

leer_datos <- function() {
  if (!file.exists(ruta_datos)) stop("No existe el archivo ", ruta_datos,
                                     call. = FALSE)
  if (grepl("\\.rds$", ruta_datos, ignore.case = TRUE)) {
    d <- data.table::as.data.table(readRDS(ruta_datos))
  } else if (grepl("\\.xlsx?$", ruta_datos, ignore.case = TRUE)) {
    comprobar_paquetes("readxl")
    d <- data.table::as.data.table(readxl::read_excel(ruta_datos, sheet = hoja_excel,
                                                      guess_max = 100000))
    cat("Leído de Excel:", ruta_datos, " hoja:", hoja_excel, "\n")
  } else {
    # Conservar el dia local escrito en Criacao: la conversion automatica a
    # UTC puede desplazar al dia anterior una creacion cerca de medianoche.
    clases_fecha <- if (!is.na(columna_fecha_creacion))
      list(character = columna_fecha_creacion) else NULL
    d <- data.table::fread(ruta_datos, encoding = "UTF-8", colClasses = clases_fecha)
  }
  fecha_original <- NULL
  if (!is.na(columna_fecha_creacion)) {
    if (!columna_fecha_creacion %in% names(d)) stop("Falta la fecha de creacion: ", columna_fecha_creacion)
    fecha_original <- d[[columna_fecha_creacion]]
  }
  faltan <- setdiff(columnas, names(d))
  if (!is.na(columna_fecha_creacion)) faltan <- setdiff(faltan, columnas["Edad"])
  if (length(faltan) > 0) {
    stop("Columnas no encontradas en el archivo: ",
         paste(faltan, collapse = ", "),
         "\nAjuste el vector 'columnas' en 00_configuracion.R.", call. = FALSE)
  }
  presentes <- columnas[columnas %in% names(d)]
  data.table::setnames(d, presentes, names(presentes))
  numericas <- setdiff(names(columnas), c("id", "gestor"))
  numericas <- intersect(numericas, names(d))
  for (v in numericas) data.table::set(d, j = v, value = a_numero(d[[v]]))
  if (!is.na(columna_fecha_creacion)) {
    f <- if (inherits(fecha_original, c("Date", "POSIXt"))) as.Date(fecha_original) else
      as.Date(substr(as.character(fecha_original), 1, 10), format = "%Y-%m-%d")
    d[, Edad := as.numeric(fecha_referencia - f) / 365.25]
  }
  if (any(!is.finite(d$Edad))) stop("Hay edades ausentes o fechas invalidas. Revise columna_fecha_creacion.")
  d[, id := as.character(id)]
  if (anyNA(d$id) || any(!nzchar(trimws(d$id))) || anyDuplicated(d$id)) stop("Hay IDs vacios o duplicados.")
  if (anyNA(d$gestor) || any(!nzchar(trimws(d$gestor)))) stop("Hay carteras sin gestor; complete el mapa antes de analizar.")
  # Seudonimización: el nombre del gestor se sustituye por un código antes de
  # cualquier análisis (3.3.4). El orden sigue el identificador configurado
  # del gestor (Trader_ID en la recogida de octubre).
  niveles_gestor <- sort(unique(as.character(d$gestor)), method = "radix")
  d[, gestor := sprintf("G%05d", match(as.character(gestor), niveles_gestor))]
  d <- incorporar_metadatos(d)
  d
}

# --- Estados y plausibilidad ------------------------------------------------------

clasificar_estados <- function(d) {
  campo_perdida <- if (exists("columna_perdida_estado", inherits = TRUE))
    columna_perdida_estado else "Drawdown"
  if (!campo_perdida %in% names(d)) stop("Falta la perdida maxima para los estados: ", campo_perdida)
  valor_perdida_estado <- d[[campo_perdida]]
  d[, perdida_extrema := !is.na(valor_perdida_estado) & valor_perdida_estado <= umbral_perdida_extrema]
  d[, volatilidad_nula := !is.na(V_3y) & V_3y < umbral_volatilidad_nula]
  d[, estado := data.table::fifelse(perdida_extrema, "perdida_extrema",
                  data.table::fifelse(volatilidad_nula, "volatilidad_nula",
                                      "activa"))]
  d[, estado := factor(estado, levels = c("activa", "volatilidad_nula",
                                          "perdida_extrema"))]
  d
}

marcar_plausibilidad <- function(d) {
  d[, flag_P1y := estado == "activa" & !is.na(P_1y) & P_1y < plaus_P1y_min]
  d[, flag_V3y := estado == "activa" & !is.na(V_3y) & V_3y > plaus_V3y_max]
  d[, flag_beta := estado == "activa" & !is.na(BetaSP) &
        abs(BetaSP) > plaus_beta_absmax]
  d[, flag_capital_neg := !is.na(Capital) & Capital < 0]
  d
}

# --- División por gestor ------------------------------------------------------------

dividir_por_gestor <- function(gestores, semilla) {
  g <- sort(unique(gestores))
  set.seed(semilla)
  expl <- sample(g, floor(length(g) / 2))
  list(exploracion = sort(expl), confirmacion = sort(setdiff(g, expl)))
}

# --- Transformaciones ------------------------------------------------------------------

asimetria <- function(x) {
  x <- x[is.finite(x)]
  m <- mean(x); s <- sd(x)
  mean(((x - m) / s)^3)
}

estimar_transformaciones <- function(d_expl, vars) {
  par <- list()
  for (v in vars) {
    x <- d_expl[[v]]
    x <- x[is.finite(x)]
    if (length(x) < 3L || length(unique(x)) < 2L) stop("Indicador sin variacion suficiente: ", v)
    if (v %in% indicador_log) {
      par[[v]] <- list(tipo = "log", lambda = NA_real_)
      if (any(x <= 0)) stop("El logaritmo requiere valores positivos: ", v)
      xt <- log(x)
    } else {
      pt <- car::powerTransform(x, family = "yjPower")
      lam <- unname(pt$lambda)
      par[[v]] <- list(tipo = "yj", lambda = lam)
      xt <- car::yjPower(x, lam)
    }
    par[[v]]$media <- mean(xt)
    par[[v]]$dt <- sd(xt)
    if (!is.finite(par[[v]]$dt) || par[[v]]$dt <= 0) stop("Escala no valida: ", v)
  }
  par
}

aplicar_transformaciones <- function(d, par) {
  out <- sapply(names(par), function(v) {
    x <- d[[v]]
    p <- par[[v]]
    xt <- if (p$tipo == "log") log(x) else car::yjPower(x, p$lambda)
    (xt - p$media) / p$dt
  })
  if (is.null(dim(out))) out <- matrix(out, nrow = 1,
                                      dimnames = list(NULL, names(par)))
  out
}

# --- Componente de ruido ----------------------------------------------------------------

estimar_regla_ruido <- function(X, cuantil = cuantil_ruido_inicial) {
  X <- as.matrix(X)
  if (any(!is.finite(X)) || is.null(colnames(X))) stop("Indicadores no validos para estimar el MCD.")
  set.seed(semilla_em)
  rob <- MASS::cov.rob(X, method = "mcd")
  list(centro = rob$center, covarianza = rob$cov, indicadores = colnames(X),
       cuantil = cuantil, corte = stats::qchisq(cuantil, df = ncol(X)),
       semilla = semilla_em)
}

aplicar_regla_ruido <- function(X, regla) {
  X <- as.matrix(X)
  if (is.null(regla) || !all(c("centro", "covarianza", "indicadores", "corte") %in% names(regla))) {
    stop("Falta la regla MCD de exploracion. Reejecute el 04; no se reestima en la confirmacion.")
  }
  if (is.null(colnames(X)) || !setequal(colnames(X), regla$indicadores)) {
    stop("Los indicadores no coinciden con los de la regla MCD de exploracion.")
  }
  X <- X[, regla$indicadores, drop = FALSE]
  if (any(!is.finite(X))) stop("Datos no finitos al aplicar la regla MCD.")
  stats::mahalanobis(X, regla$centro, regla$covarianza) > regla$corte
}

ruido_inicial <- function(X, cuantil = cuantil_ruido_inicial) {
  aplicar_regla_ruido(X, estimar_regla_ruido(X, cuantil))
}

# La referencia se fija con las asignaciones de exploracion, antes de los
# desenlaces. Los empates se resuelven por el numero de perfil, sin usar Y.
fijar_referencia <- function(cl, G) {
  n <- tabulate(cl[!is.na(cl) & cl > 0], nbins = G)
  if (!length(n) || max(n) == 0L) stop("No hay perfiles gaussianos para fijar la referencia.")
  paste0("perfil_", which.max(n))
}

contrastes_hipotesis <- function(em, referencia, perfiles) {
  niveles <- as.character(as.data.frame(em)$grupo)
  if (!referencia %in% niveles) stop("Referencia ausente en el modelo; no se sustituye.")
  destinos <- setdiff(unique(as.character(perfiles)), referencia)
  presentes <- intersect(destinos, niveles)
  ausentes <- setdiff(destinos, niveles)
  if (length(ausentes)) cat("Contrastes no estimables: perfiles ausentes:", paste(ausentes, collapse = ", "), "\n")
  if (!length(presentes)) return(data.frame())
  metodos <- lapply(presentes, function(p) as.numeric(niveles == p) - as.numeric(niveles == referencia))
  names(metodos) <- paste(presentes, "-", referencia)
  as.data.frame(summary(emmeans::contrast(em, method = metodos),
                        infer = c(TRUE, TRUE), adjust = "holm"))
}

# --- Rejilla de modelos con varios puntos de partida -------------------------------------

rejilla_mclust <- function(X, G = 1:G_max, modelos = modelos_mclust,
                           n_arr = n_arranques, tam = tam_submuestra,
                           semilla = semilla_em, ruido = usar_ruido,
                           Vinv = NULL, ruido0 = NULL) {
  n <- nrow(X)
  X <- as.matrix(X)
  if (n < 3L || any(!is.finite(X))) stop("El LPA requiere una matriz finita con al menos tres filas.")
  if (n_arr < 1L) stop("Debe haber al menos un arranque.")
  if (ruido && is.null(ruido0)) ruido0 <- ruido_inicial(X)
  if (ruido && is.null(Vinv)) Vinv <- mclust::hypvol(X, reciprocal = TRUE)
  candidatos <- if (ruido) which(!ruido0) else seq_len(n)
  tam <- min(tam, length(candidatos))
  if (!tam) stop("No hay observaciones gaussianas para inicializar el modelo.")
  subconjuntos <- vector("list", n_arr)
  tablas <- vector("list", n_arr)
  for (s in seq_len(n_arr)) {
    set.seed(semilla + s)
    sub <- sort(sample(candidatos, tam))
    subconjuntos[[s]] <- sub
    ini <- if (ruido) list(noise = ruido0, subset = sub) else list(subset = sub)
    t0 <- Sys.time()
    b <- tryCatch(
      if (ruido) mclust::mclustBIC(X, G = G, modelNames = modelos,
                                   initialization = ini, Vinv = Vinv,
                                   verbose = FALSE)
      else mclust::mclustBIC(X, G = G, modelNames = modelos,
                             initialization = ini, verbose = FALSE),
      error = function(e) { cat("Arranque", s, "falló:", conditionMessage(e), "\n"); NULL })
    if (!is.null(b)) {
      m <- matrix(NA_real_, length(G), length(modelos),
                  dimnames = list(as.character(G), modelos))
      original <- as.matrix(b)
      gg <- intersect(rownames(m), rownames(original))
      mm <- intersect(colnames(m), colnames(original))
      m[gg, mm] <- original[gg, mm, drop = FALSE]
      tablas[[s]] <- m
    }
    cat(sprintf("Arranque %d de %d: %.1f min\n", s, n_arr,
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  validas <- which(!vapply(tablas, is.null, logical(1)))
  if (!length(validas)) stop("Todos los arranques del LPA fallaron. Revise el registro.")
  arr <- array(NA_real_, c(length(G), length(modelos), length(validas)),
               dimnames = list(as.character(G), modelos, as.character(validas)))
  for (i in seq_along(validas)) arr[, , i] <- tablas[[validas[i]]]
  bic_max <- apply(arr, c(1, 2), function(z) if (all(is.na(z))) NA else max(z, na.rm = TRUE))
  arranque_max <- apply(arr, c(1, 2), function(z) if (all(is.na(z))) NA else validas[which.max(z)])
  n_alcanzan <- apply(arr, c(1, 2), function(z) {
    if (all(is.na(z))) return(NA)
    sum(abs(z - max(z, na.rm = TRUE)) < 0.01, na.rm = TRUE)
  })
  list(bic = bic_max, arranque = arranque_max, n_alcanzan = n_alcanzan,
       n_validos = length(validas), subconjuntos = subconjuntos,
       ruido = ruido, ruido0 = ruido0, Vinv = Vinv, G = G, modelos = modelos)
}

ajustar_mclust <- function(X, g, modelo, sub, ruido, ruido0 = NULL, Vinv = NULL) {
  if (ruido) {
    mclust::Mclust(X, G = g, modelNames = modelo,
                   initialization = list(noise = ruido0, subset = sub),
                   Vinv = Vinv, verbose = FALSE)
  } else {
    mclust::Mclust(X, G = g, modelNames = modelo,
                   initialization = list(subset = sub), verbose = FALSE)
  }
}

# Calidad de una solución. Con ruido, la última columna de z es el ruido y la
# clasificación 0 corresponde al ruido.
resumen_solucion <- function(m) {
  z <- m$z
  cl <- m$classification
  G <- m$G
  K <- ncol(z)
  n <- nrow(z)
  props <- table(factor(cl, levels = c(seq_len(G), if (K > G) 0)))
  prop_gauss <- as.numeric(props[as.character(seq_len(G))]) / n
  entropia <- if (K > 1) {
    zz <- pmax(z, 1e-300)
    1 - sum(-z * log(zz)) / (n * log(K))
  } else NA_real_
  clase_col <- ifelse(cl == 0, K, cl)
  avepp <- vapply(seq_len(K), function(k) {
    i <- which(clase_col == k)
    if (length(i) == 0) NA_real_ else mean(z[i, k])
  }, numeric(1))
  names(avepp) <- c(paste0("perfil_", seq_len(G)), if (K > G) "ruido")
  list(G = G, modelo = m$modelName, bic = as.numeric(m$bic), icl = as.numeric(mclust::icl(m)),
       loglik = m$loglik, prop_gauss = prop_gauss,
       prop_ruido = if (K > G) mean(cl == 0) else 0,
       min_prop_gauss = min(prop_gauss), entropia = entropia,
       avepp = avepp, min_avepp_gauss = if (all(is.na(avepp[seq_len(G)]))) NA_real_ else
         min(avepp[seq_len(G)], na.rm = TRUE))
}

# Mejor modelo de covarianza por cada G, reajustado con su mejor arranque.
tabla_por_G <- function(X, rej) {
  filas <- list(); modelos_aj <- list()
  for (gi in seq_along(rej$G)) {
    g <- rej$G[gi]
    fila <- setNames(as.numeric(rej$bic[gi, ]), colnames(rej$bic))
    if (all(is.na(fila))) {
      filas[[gi]] <- data.frame(G = g, modelo = NA, BIC = NA, ICL = NA,
                                n_arranques_max = NA, min_prop_gauss = NA,
                                prop_ruido = NA, entropia = NA,
                                min_avepp_gauss = NA, admisible = FALSE)
      next
    }
    # La regla descarta soluciones pequenas ANTES de elegir la familia.
    # Si la mejor familia es inadmisible, probar la siguiente por BIC.
    orden <- names(sort(fila[is.finite(fila)], decreasing = TRUE))
    m <- NULL; primero <- NULL; mod <- orden[1L]; s <- NA_integer_
    for (candidato in orden) {
      si <- rej$arranque[gi, candidato]
      mi <- tryCatch(ajustar_mclust(X, g, candidato, rej$subconjuntos[[si]], rej$ruido,
                                    rej$ruido0, rej$Vinv), error = function(e) NULL)
      if (is.null(mi) || is.null(mi$z)) next
      if (is.null(primero)) primero <- list(m = mi, mod = candidato, s = si)
      if (resumen_solucion(mi)$min_prop_gauss >= umbral_tam_min) {
        m <- mi; mod <- candidato; s <- si; break
      }
    }
    if (is.null(m) && !is.null(primero)) {
      m <- primero$m; mod <- primero$mod; s <- primero$s
    }
    if (is.null(m)) {
      filas[[gi]] <- data.frame(G = g, modelo = mod, BIC = max(fila, na.rm = TRUE),
                                ICL = NA, n_arranques_max = rej$n_alcanzan[gi, mod],
                                min_prop_gauss = NA, prop_ruido = NA,
                                entropia = NA, min_avepp_gauss = NA,
                                admisible = FALSE)
      next
    }
    r <- resumen_solucion(m)
    modelos_aj[[as.character(g)]] <- m
    filas[[gi]] <- data.frame(G = g, modelo = mod, BIC = r$bic, ICL = r$icl,
                              n_arranques_max = rej$n_alcanzan[gi, mod],
                              min_prop_gauss = r$min_prop_gauss,
                              prop_ruido = r$prop_ruido, entropia = r$entropia,
                              min_avepp_gauss = r$min_avepp_gauss,
                              admisible = r$min_prop_gauss >= umbral_tam_min)
  }
  list(tabla = do.call(rbind, filas), modelos = modelos_aj)
}

# Regla de decisión de la sección 3.7.5 y de la adenda del 25/10/2026.
aplicar_regla <- function(tab, verbose = TRUE) {
  pasos <- character(0)
  nota <- function(...) { txt <- paste0(...); pasos <<- c(pasos, txt);
                          if (verbose) cat("-", txt, "\n") }
  adm <- tab[!is.na(tab$admisible) & tab$admisible & is.finite(tab$BIC), , drop = FALSE]
  adm <- adm[order(adm$G), ]
  nota("Soluciones admisibles: G = ", paste(adm$G, collapse = ", "))
  if (nrow(adm) == 0) stop("No hay soluciones admisibles.")
  mejor_icl <- function(a) {
    if (all(!is.finite(a$ICL))) a$G[which.max(a$BIC)] else a$G[which.max(a$ICL)]
  }
  if (nrow(adm) == 1L) return(list(G = adm$G[1L], modelo = adm$modelo[1L], pasos = pasos))
  if (!(2 %in% adm$G) || !(1 %in% adm$G)) {
    if (!(1 %in% adm$G) || !(2 %in% adm$G)) {
      nota("No están disponibles G = 1 y G = 2 a la vez; se decide por el mayor ICL.")
      g <- mejor_icl(adm)
      return(list(G = g, modelo = adm$modelo[adm$G == g], pasos = pasos))
    }
  }
  ref <- adm$BIC[adm$G == 2] - adm$BIC[adm$G == 1]
  nota(sprintf("Aumento del BIC de 1 a 2 perfiles: %.2f", ref))
  if (ref <= 0) {
    nota("Dos perfiles no mejoran el BIC de uno: se acepta la solución de un perfil.")
    return(list(G = 1, modelo = adm$modelo[adm$G == 1], pasos = pasos))
  }
  g_codo <- NA
  for (i in seq_len(nrow(adm) - 1)) {
    if (adm$G[i] < 2) next
    if (adm$G[i + 1L] != adm$G[i] + 1L) {
      nota("Salto entre G no consecutivos: no se utiliza para calcular el codo.")
      next
    }
    aumento <- adm$BIC[i + 1] - adm$BIC[i]
    nota(sprintf("G = %d -> %d: aumento %.2f (%.1f %% del aumento inicial)",
                 adm$G[i], adm$G[i + 1], aumento, 100 * aumento / ref))
    if (aumento < umbral_codo * ref) { g_codo <- adm$G[i]; break }
  }
  if (is.na(g_codo)) {
    g_elegido <- mejor_icl(adm)
    nota("El aumento no baja del 5 % antes del máximo: se elige el mayor ICL, G = ",
         g_elegido)
  } else {
    g_elegido <- g_codo
    nota("Regla del codo: G = ", g_codo)
  }
  g_icl <- mejor_icl(adm)
  nota("Máximo del ICL: G = ", g_icl)
  if (g_icl < g_elegido) {
    av <- adm$min_avepp_gauss[adm$G == g_icl]
    if (!is.na(av) && av >= umbral_avepp) {
      nota(sprintf("El ICL favorece un G menor con AvePP mínima %.3f >= %.2f: se adopta G = %d",
                   av, umbral_avepp, g_icl))
      g_elegido <- g_icl
    } else {
      nota(sprintf("El ICL favorece G = %d, pero su AvePP mínima es %.3f: se mantiene G = %d",
                   g_icl, av, g_elegido))
    }
  }
  bic_eleg <- adm$BIC[adm$G == g_elegido]
  menores <- adm[adm$G < g_elegido & abs(adm$BIC - bic_eleg) < delta_bic_equiv &
                   !is.na(adm$min_avepp_gauss) & adm$min_avepp_gauss >= umbral_avepp, , drop = FALSE]
  if (nrow(menores) > 0) {
    g_eq <- min(menores$G)
    nota(sprintf("G = %d tiene un BIC equivalente (diferencia < %d) y AvePP suficiente: se adopta G = %d",
                 g_eq, delta_bic_equiv, g_eq))
    g_elegido <- g_eq
  }
  nota("Solución elegida: G = ", g_elegido, ", modelo ",
       adm$modelo[adm$G == g_elegido])
  list(G = g_elegido, modelo = adm$modelo[adm$G == g_elegido], pasos = pasos)
}

# --- Comparación de particiones ----------------------------------------------------------

ari_seguro <- function(a, b) {
  if (length(a) != length(b)) stop("El ARI requiere las mismas observaciones.")
  if (anyNA(a) || anyNA(b)) stop("El ARI no admite etiquetas ausentes.")
  if (length(a) < 2L) return(NA_real_)
  if (length(unique(a)) == 1L && length(unique(b)) == 1L) return(1)
  mclust::adjustedRandIndex(a, b)
}

# Alinea las etiquetas gaussianas de 'nueva' con las de 'ref' por máxima
# superposición. El ruido (0) no se alinea.
alinear <- function(ref, nueva, G) {
  tab <- table(factor(ref, levels = 1:G), factor(nueva, levels = 1:G))
  asig <- clue::solve_LSAP(tab, maximum = TRUE)
  mapa <- integer(G); mapa[as.integer(asig)] <- 1:G
  out <- nueva
  out[nueva > 0] <- mapa[nueva[nueva > 0]]
  out
}

jaccard_perfiles <- function(ref, nueva, G) {
  vapply(1:G, function(k) {
    a <- ref == k; b <- nueva == k
    u <- sum(a | b)
    if (u == 0) NA_real_ else sum(a & b) / u
  }, numeric(1))
}

# --- Corrección BCH ----------------------------------------------------------------

# Las clases sin ninguna cartera asignada (por ejemplo, el ruido en alguna
# remuestra) se omiten: su columna de pesos queda en NA.
pesos_bch <- function(z, cl) {
  K <- ncol(z)
  clase <- ifelse(cl == 0, K, cl)
  activas <- which(tabulate(clase, K) > 0 & colSums(z) > 1e-8)
  D <- t(sapply(activas, function(s)
    tapply(z[, s], factor(clase, levels = activas), sum) / sum(z[, s])))
  D <- matrix(D, length(activas), length(activas))
  D[is.na(D)] <- 0
  Winv <- tryCatch(solve(D), error = function(e) {
    stop("La matriz BCH no es invertible; no se reemplaza por una inversa generalizada. ",
         "Revise la calidad de clasificacion y registre la limitacion.",call.=FALSE)
  })
  W <- matrix(NA_real_, K, K)
  W[activas, activas] <- Winv
  W[clase, , drop = FALSE]
}

medias_bch <- function(y, w, sel = rep(TRUE, length(y))) {
  ok <- !is.na(sel) & sel & is.finite(y)
  if (!any(ok)) return(rep(NA_real_, ncol(w)))
  numerador <- colSums(w[ok, , drop = FALSE] * y[ok])
  denominador <- colSums(w[ok, , drop = FALSE])
  ifelse(is.finite(denominador) & abs(denominador) > 1e-10,
          numerador / denominador, NA_real_)
}
