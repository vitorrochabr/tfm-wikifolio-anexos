# Exploracion posterior G=3 (candidata), G=2 y G=7 (comparaciones).
# No modifica ni vuelve a seleccionar la solucion principal.

especificacion_complementaria <- function() list(
  fecha = "2026-10-30", naturaleza = "exploracion posterior",
  G = c(3L, 2L, 7L), n_arranques = 20L, B = 100L,
  tam_submuestra = 2000L, semilla_em = 20010531L,
  semilla_bootstrap = 20010532L, jaccard_estable = .75,
  jaccard_disuelto = .50, ari_referencia = .65, tolerancia_BIC = .01,
  bootstrap_arranques = 1L, ruido = TRUE,
  confirmacion = "mitad ya utilizada; no es una nueva validacion independiente")

guardar_atomico <- function(x, destino) {
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(destino)) stop("No se sobrescribe un checkpoint: ", destino)
  temporal <- tempfile(".parcial_", tmpdir = dirname(destino))
  on.exit(unlink(temporal), add = TRUE)
  saveRDS(x, temporal, version = 3)
  if (!file.rename(temporal, destino)) stop("No se pudo guardar: ", destino)
  invisible(destino)
}

escribir_csv <- function(x, destino) {
  # Los CSV son vistas reconstruibles de los checkpoints inmutables.
  data.table::fwrite(x, destino, na = "NA")
}

comprobar_modelo <- function(m, G, familia, n) {
  !is.null(m) && identical(as.integer(m$G), as.integer(G)) &&
    identical(m$modelName, familia) && length(m$bic) == 1L &&
    is.finite(m$bic) && is.finite(m$loglik) &&
    length(m$classification) == n && !anyNA(m$classification) &&
    all(m$classification %in% 0:G) &&
    is.matrix(m$z) && nrow(m$z) == n && ncol(m$z) == G + 1L &&
    all(is.finite(m$z)) && all(m$z >= 0) &&
    max(abs(rowSums(m$z) - 1)) < 1e-6
}

intentar_ajuste <- function(X, G, familia, sub, ruido0, Vinv) {
  avisos <- character(); error <- NA_character_; inicio <- Sys.time()
  m <- tryCatch(withCallingHandlers(
    ajustar_mclust(X, G, familia, sub, TRUE, ruido0, Vinv),
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error = function(e) { error <<- conditionMessage(e); NULL })
  ok <- comprobar_modelo(m, G, familia, nrow(X))
  if (!ok && is.na(error)) error <- "Modelo incompleto, no finito o de dimension inesperada"
  list(ok = ok, modelo = if (ok) m else NULL,
       avisos = unique(avisos), error = error,
       segundos = as.numeric(difftime(Sys.time(), inicio, units = "secs")))
}

checkpoint <- function(destino, identidad, calcular) {
  if (file.exists(destino)) {
    x <- readRDS(destino)
    if (!identical(x$identidad, identidad)) stop("Checkpoint incompatible: ", destino)
    cat("  Guardado: ", basename(destino), " (no se repite)\n", sep = "")
    return(x)
  }
  x <- calcular()
  x$identidad <- identidad
  x$terminado <- format(Sys.time(), tz = "Europe/Budapest", usetz = TRUE)
  guardar_atomico(x, destino)
  x
}

perfil_tabla <- function(m) {
  r <- resumen_solucion(m)
  etiquetas <- c(seq_len(m$G), 0L)
  data.frame(perfil = etiquetas,
    n = as.integer(table(factor(m$classification, levels = etiquetas))),
    proporcion = as.numeric(table(factor(m$classification, levels = etiquetas))) / nrow(m$data),
    AvePP = unname(r$avepp))
}

tabla_arranques <- function(intentos, original, tolerancia) {
  validos <- which(vapply(intentos, function(a) a$ok, logical(1)))
  if (!length(validos)) stop("Ningun arranque produjo un ajuste valido; se conservan los fallos.")
  bics <- vapply(intentos[validos], function(a) as.numeric(a$modelo$bic), numeric(1))
  mejor <- validos[which.max(bics)]
  mb <- intentos[[mejor]]$modelo
  filas <- lapply(seq_along(intentos), function(s) {
    a <- intentos[[s]]; m <- a$modelo
    data.frame(arranque = s, valido = a$ok,
      BIC = if (a$ok) as.numeric(m$bic) else NA_real_,
      log_verosimilitud = if (a$ok) m$loglik else NA_real_,
      delta_BIC_mejor_20 = if (a$ok) as.numeric(mb$bic - m$bic) else NA_real_,
      ARI_mejor_20 = if (a$ok) ari_seguro(mb$classification, m$classification) else NA_real_,
      delta_BIC_original_04 = if (a$ok && !is.null(original)) as.numeric(original$bic - m$bic) else NA_real_,
      ARI_original_04 = if (a$ok && !is.null(original)) ari_seguro(original$classification, m$classification) else NA_real_,
      alcanza_maximo = if (a$ok) abs(mb$bic - m$bic) < tolerancia else FALSE,
      ruido_n = if (a$ok) sum(m$classification == 0L) else NA_integer_,
      segundos = a$segundos, avisos = paste(a$avisos, collapse = " | "), error = a$error)
  })
  list(tabla = do.call(rbind, filas), mejor_arranque = mejor,
       n_maximo = sum(vapply(filas, function(x) x$alcanza_maximo, logical(1))),
       modelo_mejor = mb)
}

alinear_bootstrap <- function(m, idx, Xb, referencia, G) {
  unico <- !duplicated(idx); ids <- idx[unico]
  clb <- m$classification[unico]
  tab <- table(factor(referencia[ids], levels = 1:G), factor(clb, levels = 1:G))
  asig <- as.integer(clue::solve_LSAP(tab, maximum = TRUE))
  mapa <- integer(G); mapa[asig] <- 1:G
  cl_al <- clb; cl_al[clb > 0] <- mapa[clb[clb > 0]]
  z_al <- m$z; z_al[, mapa] <- m$z[, 1:G, drop = FALSE]
  centroides <- t(vapply(seq_len(G), function(k) {
    if (sum(z_al[, k]) == 0) rep(NA_real_, ncol(Xb)) else
      colSums(z_al[, k] * Xb) / sum(z_al[, k])
  }, numeric(ncol(Xb))))
  cl_todas <- m$classification
  cl_todas[cl_todas > 0] <- mapa[cl_todas[cl_todas > 0]]
  list(jaccard = jaccard_perfiles(referencia[ids], cl_al, G),
       mapa = mapa, tabla_superposicion = tab, centroides = centroides,
       remuestra = list(ids = idx, z = z_al, cl = cl_todas))
}

ejecutar_etapa <- function(etapa, f, salida, huella, limite_nuevos = Inf) {
  # limite_nuevos solo se usa por el test artificial para simular un corte.
  stopifnot(etapa %in% 1:3)
  p <- f$especificacion
  dir.create(salida, recursive = TRUE, showWarnings = FALSE)
  fin <- file.path(salida, sprintf("ETAPA_%02d_COMPLETA.rds", etapa))
  if (file.exists(fin)) {
    stopifnot(identical(readRDS(fin)$huella, huella))
    cat("Etapa ya terminada. Se conservan sus resultados, sin reestimacion.\n")
    return(invisible(readRDS(fin)))
  }
  if (etapa > 1L) {
    anterior <- file.path(salida, sprintf("ETAPA_%02d_COMPLETA.rds", etapa - 1L))
    if (!file.exists(anterior)) stop("Ejecute primero la etapa ", etapa - 1L)
    stopifnot(identical(readRDS(anterior)$huella, huella))
  }
  nuevos <- 0L
  medir_corte <- function() {
    nuevos <<- nuevos + 1L
    if (nuevos >= limite_nuevos) stop("CORTE_ARTIFICIAL_PARA_TEST")
  }
  resumen_global <- list()
  for (G in p$G) {
    clave <- as.character(G); original <- f$modelos[[clave]]
    familia <- original$modelName
    out <- file.path(salida, paste0("G", G), sprintf("%02d", etapa))
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    cat("\nEXPLORACION POSTERIOR: G=", G, ", familia=", familia, ", etapa=", etapa, "\n", sep = "")
    if (etapa %in% c(1L, 3L)) {
      X <- if (etapa == 1L) f$X_expl else f$X_conf
      r0 <- if (etapa == 1L) f$ruido0 else aplicar_regla_ruido(X, f$regla_ruido)
      candidatos <- which(!r0)
      intentos <- vector("list", p$n_arranques)
      for (s in seq_len(p$n_arranques)) {
        identidad <- list(huella = huella, etapa = etapa, G = G, intento = s)
        archivo <- file.path(out, sprintf("arranque_%02d.rds", s))
        existia <- file.exists(archivo)
        intentos[[s]] <- checkpoint(archivo, identidad, function() {
          set.seed(p$semilla_em + s)
          sub <- sort(sample(candidatos, min(p$tam_submuestra, length(candidatos))))
          if (etapa == 1L) stopifnot(identical(sub, f$subconjuntos[[s]]))
          a <- intentar_ajuste(X, G, familia, sub, r0, f$Vinv)
          a$subconjunto <- sub; a$semilla <- p$semilla_em + s
          a
        })
        a <- intentos[[s]]
        cat(sprintf("  Arranque %d/%d: %s, %.1f s\n", s, p$n_arranques,
          if (a$ok) "OK" else "FALLO (conservado)", a$segundos)); flush.console()
        if (!existia) medir_corte()
      }
      r <- tabla_arranques(intentos, if (etapa == 1L) original else NULL, p$tolerancia_BIC)
      escribir_csv(r$tabla, file.path(out, "arranques.csv"))
      if (etapa == 1L) {
        # La referencia sigue siendo el modelo original; el diagnostico no lo sustituye.
        escribir_csv(perfil_tabla(original), file.path(out, "perfiles_originales_04.csv"))
        r$resumen <- data.frame(G = G, familia = familia,
          BIC_original = as.numeric(original$bic), BIC_mejor_repetido = as.numeric(r$modelo_mejor$bic),
          arranque_mejor = r$mejor_arranque, validos = sum(r$tabla$valido),
          alcanza_maximo = r$n_maximo, mayoria_del_total = r$n_maximo > p$n_arranques / 2,
          max_diferencia_BIC_original = max(abs(r$tabla$delta_BIC_original_04), na.rm = TRUE))
      } else {
        pred <- predict(original, newdata = X)
        mc <- r$modelo_mejor
        ari <- ari_seguro(pred$classification, mc$classification)
        ok <- pred$classification > 0L & mc$classification > 0L
        rc <- resumen_solucion(mc)
        r$prediccion_exploracion <- pred
        r$ari <- ari
        r$resumen <- data.frame(G = G, familia = familia, n = nrow(X),
          arranque_mejor = r$mejor_arranque, validos = sum(r$tabla$valido),
          BIC = as.numeric(mc$bic), ARI_con_ruido = ari,
          ARI_sin_ruido = ari_seguro(pred$classification[ok], mc$classification[ok]),
          n_sin_ruido = sum(ok), umbral_ARI = p$ari_referencia,
          cumple_ARI = is.finite(ari) && ari >= p$ari_referencia,
          min_proporcion_gauss = rc$min_prop_gauss, min_AvePP_gauss = rc$min_avepp_gauss,
          ruido_n = sum(mc$classification == 0L))
        cruzada <- table(prediccion_exploracion = factor(pred$classification, levels = c(1:G, 0)),
          reestimacion = factor(mc$classification, levels = c(1:G, 0)))
        cr <- data.frame(prediccion_exploracion = rownames(cruzada),
          as.data.frame.matrix(cruzada), check.names = FALSE)
        escribir_csv(cr, file.path(out, "cruzada.csv"))
        escribir_csv(perfil_tabla(mc), file.path(out, "perfiles_reestimados.csv"))
      }
      escribir_csv(r$resumen, file.path(out, "resumen.csv"))
      final_G <- file.path(out, "resultado.rds")
      if (!file.exists(final_G)) guardar_atomico(r, final_G)
      resumen_global[[clave]] <- r$resumen
    } else {
      grupos <- split(seq_len(nrow(f$X_expl)), f$gestores_expl)
      nombres <- names(grupos)
      intentos <- vector("list", p$B)
      for (b in seq_len(p$B)) {
        identidad <- list(huella = huella, etapa = etapa, G = G, intento = b)
        archivo <- file.path(out, sprintf("remuestra_%03d.rds", b))
        existia <- file.exists(archivo)
        intentos[[b]] <- checkpoint(archivo, identidad, function() {
          set.seed(p$semilla_bootstrap + b)
          elegidos <- sample(nombres, length(nombres), replace = TRUE)
          idx <- unlist(grupos[elegidos], use.names = FALSE)
          Xb <- f$X_expl[idx, , drop = FALSE]; r0 <- f$ruido0[idx]
          candidatos <- which(!r0)
          sub <- sort(sample(candidatos, min(p$tam_submuestra, length(candidatos))))
          a <- intentar_ajuste(Xb, G, familia, sub, r0, f$Vinv)
          a$semilla <- p$semilla_bootstrap + b
          a$gestores_sorteados <- elegidos; a$ids <- idx; a$subconjunto <- sub
          if (a$ok) a$alineado <- alinear_bootstrap(a$modelo, idx, Xb, original$classification, G)
          a
        })
        a <- intentos[[b]]
        cat(sprintf("  Remuestra %d/%d: %s, %.1f s\n", b, p$B,
          if (a$ok) "OK" else "FALLO (conservado)", a$segundos)); flush.console()
        if (!existia) medir_corte()
      }
      jac <- matrix(NA_real_, p$B, G, dimnames = list(NULL, paste0("perfil_", 1:G)))
      validos <- vapply(intentos, function(a) a$ok, logical(1))
      for (b in which(validos)) jac[b, ] <- intentos[[b]]$alineado$jaccard
      escribir_csv(data.frame(remuestra = seq_len(p$B), valido = validos, jac), file.path(out, "jaccard_remuestras.csv"))
      diagnostico <- do.call(rbind, lapply(seq_len(p$B), function(b) {
        a <- intentos[[b]]
        data.frame(remuestra = b, valido = a$ok, segundos = a$segundos,
          BIC = if (a$ok) as.numeric(a$modelo$bic) else NA_real_,
          avisos = paste(a$avisos, collapse = " | "), error = a$error)
      }))
      escribir_csv(diagnostico, file.path(out, "estado_intentos.csv"))
      if (!any(validos)) stop("Ninguna remuestra produjo ajuste valido; fallos conservados.")
      media <- colMeans(jac, na.rm = TRUE)
      tabla <- data.frame(G = G, familia = familia, perfil = seq_len(G),
        intentos = p$B, ajustes_validos = sum(validos),
        n_Jaccard_definido = colSums(is.finite(jac)),
        media = media, mediana = apply(jac, 2, median, na.rm = TRUE),
        p_estable = colMeans(jac >= p$jaccard_estable, na.rm = TRUE),
        p_disuelto = colMeans(jac < p$jaccard_disuelto, na.rm = TRUE),
        lectura = ifelse(is.nan(media), "sin Jaccard definido",
          ifelse(media >= p$jaccard_estable, "estable",
            ifelse(media < p$jaccard_disuelto, "se disuelve", "intermedio"))))
      escribir_csv(tabla, file.path(out, "jaccard_resumen.csv"))
      final_G <- file.path(out, "resultado.rds")
      if (!file.exists(final_G)) guardar_atomico(list(jaccard = jac, tabla = tabla,
        intentos = p$B, validos = sum(validos)), final_G)
      resumen_global[[clave]] <- tabla
    }
  }
  tabla_global <- do.call(rbind, resumen_global)
  escribir_csv(tabla_global, file.path(salida, sprintf("RESUMEN_ETAPA_%02d.csv", etapa)))
  resultado <- list(huella = huella, etapa = etapa,
    terminado = format(Sys.time(), tz = "Europe/Budapest", usetz = TRUE),
    naturaleza = p$naturaleza, resumen = tabla_global)
  guardar_atomico(resultado, fin)
  print(tabla_global, row.names = FALSE)
  cat("\nETAPA COMPLETA. Resultados: ", normalizePath(salida), "\n", sep = "")
  invisible(resultado)
}
