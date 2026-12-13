# ==============================================================================
# 11_variables_distales.R
# Relación de los perfiles con la atención y el capital (3.9).
#  - Medias y proporciones por perfil con pesos BCH, sin covariables.
#  - Presencia de capital: principal entre invertibles; todas como sensibilidad.
#    Los pesos BCH se calibran antes del filtro de investibilidad.
#  - Medias modales sin covariables, para comparar con las BCH.
#  - Modelos con la edad como covariable y asignación modal (sensibilidad):
#    logit para la presencia de capital, lineal en logaritmos para la cuantía
#    y binomial negativa para los watchlistings; errores agrupados por gestor.
#  - H1/referencia y H2/referencia: una familia Holm por variable distal.
#  - Todos los pares adicionales: otra familia Holm, descriptiva.
# La referencia se fija en exploración y se conserva en la réplica.
# Las carteras con volatilidad nula y con pérdida extrema entran como grupos
# observados; las asignadas al ruido quedan fuera y se describen aparte.
# Muestra principal: mitad de exploración. Réplica: mitad de confirmación.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(mclust); library(sandwich);
  library(lmtest); library(emmeans)})
dir_salida <- iniciar_ejecucion("11_variables_distales")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
lpa <- ultimo_resultado("04_lpa_exploracion", "lpa_exploracion.rds")
per <- ultimo_resultado("10_descripcion_perfiles", "perfiles.rds")
boot <- tryCatch(ultimo_resultado("06_estabilidad_bootstrap", "bootstrap.rds"),
                 error = function(e) NULL)
m0 <- lpa$modelo
G <- m0$G
d <- div$d
if (!"invertible" %in% names(d) || !any(!is.na(d$invertible)))
  stop("Falta el criterio analitico de certificado emitido. Integre Certificado_ConISIN y reejecute desde el 01; no se supone que todas sean invertibles.")
referencia <- per$referencia
if (is.null(referencia) || !identical(referencia, fijar_referencia(m0$classification, G))) {
  stop("Falta la referencia fijada en exploracion o no coincide. Reejecute el 10.")
}

preparar <- function(x) {
  x <- copy(x)
  x[, capital := capital_corr]
  x[, tiene_capital := as.numeric(capital > 0)]
  x[, log_capital := log(fifelse(is.finite(capital) & capital > 0, capital, NA_real_))]
  x
}

analizar <- function(act, z, cl, estados, etiqueta, referencia, intervalos = NULL) {
  titulo(paste("Segunda etapa:", etiqueta))
  act <- preparar(act); estados <- preparar(estados)
  K <- ncol(z)
  nombres_K <- c(paste0("perfil_", 1:G), if (K > G) "ruido")
  W <- pesos_bch(z, cl)
  cat("BCH: pesos calculados con las", nrow(act), "carteras activas de esta mitad, antes de restringir la media.\n")

  cat("Medias y proporciones con corrección BCH (sin covariables):\n")
  bch <- data.table(grupo = nombres_K,
                    prop_con_capital = medias_bch(act$tiene_capital, W, act$invertible),
                    media_log_capital = medias_bch(act$log_capital, W, act$capital > 0),
                    media_watch = medias_bch(act$Watch, W))
  bch_todas <- data.table(grupo = nombres_K,
    prop_con_capital_todas = medias_bch(act$tiene_capital, W))
  if (!is.null(intervalos)) bch <- merge(bch, intervalos, by = "grupo", all.x = TRUE, sort = FALSE)
  if (!is.null(intervalos)) bch_todas <- merge(bch_todas,
    intervalos[, .(grupo, prop_con_capital_todas_ic, n_remuestras_presencia_todas_validas)],
    by = "grupo", all.x = TRUE, sort = FALSE)
  print(bch)
  cat("\nSensibilidad BCH de presencia: todas las carteras activas, con los mismos pesos.\n")
  print(bch_todas)

  act[, grupo := factor(ifelse(cl == 0, "ruido", paste0("perfil_", cl)), levels = nombres_K)]
  cat("\nMedias modales sin covariables (incluye los estados observados):\n")
  todos <- rbind(act[, .(grupo = as.character(grupo), gestor, Edad, tiene_capital,
                          log_capital, Watch, invertible)],
                 estados[, .(grupo = as.character(estado), gestor, Edad, tiene_capital,
                             log_capital, Watch, invertible)])
  modal <- todos[, .(n = .N,
                     n_invertibles = sum(invertible %in% TRUE),
                     n_investibilidad_ausente = sum(is.na(invertible)),
                     n_capital_observado_invertibles = sum(invertible %in% TRUE & is.finite(tiene_capital)),
                     prop_con_capital = if (any(invertible %in% TRUE & is.finite(tiene_capital)))
                       mean(tiene_capital[invertible %in% TRUE], na.rm = TRUE) else NA_real_,
                     prop_con_capital_todas = mean(tiene_capital, na.rm = TRUE),
                     n_con_capital = sum(tiene_capital, na.rm = TRUE),
                     media_log_capital = mean(log_capital, na.rm = TRUE),
                     mediana_capital_positivo = as.double(median(exp(log_capital), na.rm = TRUE)),
                     media_watch = mean(Watch, na.rm = TRUE),
                     mediana_watch = as.double(median(Watch, na.rm = TRUE)),
                     prop_watch_cero = mean(Watch == 0, na.rm = TRUE)), by = grupo]
  print(modal)

  cat("\nCarteras asignadas al ruido (fuera de la comparación principal):\n")
  print(summary(act[grupo == "ruido", c(indicadores, "Capital", "Watch", "Edad"), with = FALSE]))

  datos_m <- todos[grupo != "ruido"]
  ref <- referencia
  if (!any(as.character(act$grupo) == ref)) {
    cat("\nReferencia fija ausente:", ref,
        ". Se conservan las tablas descriptivas; no se sustituye la referencia ni se estiman sus contrastes.\n")
    return(list(bch = bch, bch_presencia_todas = bch_todas, modal = modal,
                presencia = NULL, presencia_todas_sensibilidad = NULL, cuantia = NULL,
                watch = NULL, referencia = ref, estado = "referencia_ausente"))
  }
  niveles <- c(ref, setdiff(c(paste0("perfil_", 1:G), "volatilidad_nula", "perdida_extrema"), ref))
  niveles <- niveles[niveles %in% unique(datos_m$grupo)]
  datos_m[, grupo := factor(grupo, levels = niveles)]
  cat("\nPerfil de referencia (fijado en la exploracion):", ref, "\n")

  ajustar <- function(modelo, nombre, escala) {
    cat("\n##", nombre, "\n")
    if (!identical(levels(model.frame(modelo)$grupo)[1L], ref)) {
      stop("La referencia fija no esta disponible en los datos validos de este modelo: ", ref)
    }
    V <- vcovCL(modelo, cluster = ~ gestor)
    print(coeftest(modelo, vcov. = V))
    ci <- coefci(modelo, vcov. = V)
    cat("\n", escala, " (exp de los coeficientes) con IC al 95 %:\n", sep = "")
    print(round(exp(cbind(estimacion = coef(modelo), ci)), 4))
    em <- emmeans(modelo, ~ grupo, vcov. = V)
    pares <- summary(pairs(em, adjust = "holm"), infer = TRUE)
    col_inf <- grep("LCL|lower", names(pares), value = TRUE)[1]
    col_sup <- grep("UCL|upper", names(pares), value = TRUE)[1]
    pares$razon <- exp(pares$estimate)
    pares$razon_inf <- exp(pares[[col_inf]])
    pares$razon_sup <- exp(pares[[col_sup]])
    cat("\nTodos los pares: familia descriptiva con Holm propio dentro de esta variable.\n")
    print(pares)
    hip <- contrastes_hipotesis(em, ref, c(per$perfil_H1, per$perfil_H2))
    cat("\nHipotesis: familia Holm separada (H1:", per$perfil_H1, "; H2:", per$perfil_H2,
        "; referencia fija:", ref, "). Cada razon es perfil / referencia.\n")
    if (nrow(hip)) {
      hip$razon <- exp(hip$estimate)
      hip$razon_inf <- exp(hip[[col_inf]])
      hip$razon_sup <- exp(hip[[col_sup]])
      print(hip)
    } else {
      cat("Sin contrastes distintos y estimables contra la referencia.\n")
    }
    list(modelo = modelo, vcov = V, pares = pares, hipotesis = hip)
  }

  datos_m <- datos_m[!is.na(Edad)]
  muestra_presencia <- datos_m[, .(n_todas = .N,
    n_invertibles = sum(invertible %in% TRUE),
    n_no_invertibles = sum(invertible %in% FALSE),
    n_investibilidad_ausente = sum(is.na(invertible)),
    n_capital_observado_invertibles = sum(invertible %in% TRUE & is.finite(tiene_capital))), by = grupo]
  cat("\nPoblaciones para la primera parte del capital:\n")
  print(muestra_presencia)
  presencia <- function(datos, nombre) {
    datos <- copy(datos[is.finite(tiene_capital)])
    datos[, grupo := droplevels(grupo)]
    motivo <- if (!nrow(datos)) "sin observaciones validas" else
      if (!ref %in% as.character(datos$grupo)) "referencia fija ausente en este dominio" else
      if (nlevels(datos$grupo) < 2L) "un solo grupo observado" else
      if (length(unique(datos$tiene_capital)) < 2L) "respuesta sin variacion" else NULL
    if (!is.null(motivo)) {
      cat("\n", nombre, ": no estimable (", motivo, "). No se sustituye la referencia.\n", sep = "")
      return(list(modelo = NULL, estado = "no_estimable", motivo = motivo, n = nrow(datos)))
    }
    m1 <- glm(tiene_capital ~ grupo + Edad, family = binomial, data = datos)
    out <- ajustar(m1, nombre, "Cocientes de odds")
    out$estado <- "estimado";out$n <- nobs(m1)
    out
  }
  r1 <- presencia(datos_m[invertible %in% TRUE], "Presencia de capital: solo invertibles (logit principal)")
  r1_todas <- presencia(datos_m, "Presencia de capital: todas (logit de sensibilidad)")
  m2 <- lm(log_capital ~ grupo + Edad, data = datos_m[tiene_capital == 1])
  r2 <- ajustar(m2, "Cuantía del capital entre las carteras con capital (log)",
                "Cocientes de medias geométricas")
  m3 <- MASS::glm.nb(Watch ~ grupo + Edad, data = datos_m)
  r3 <- ajustar(m3, "Watchlistings (binomial negativa)", "Razones de recuentos medios esperados")
  cat("\nParámetro de dispersión theta de la binomial negativa:", round(m3$theta, 4), "\n")
  list(bch = bch, bch_presencia_todas = bch_todas, modal = modal,
       presencia = r1, presencia_todas_sensibilidad = r1_todas,
       muestra_presencia = muestra_presencia,
       bch_n_calibracion = nrow(act),
       bch_n_invertibles = sum(act$invertible %in% TRUE),
       cuantia = r2, watch = r3, referencia = ref)
}

# --- Exploración -------------------------------------------------------------------
expl <- div$expl
cl <- m0$classification
estados_expl <- d[mitad == "exploracion" & estado != "activa"]

ic <- NULL
if (!is.null(boot)) {
  titulo("Intervalos de las medias BCH (remuestras por gestor del script 06)")
  act_p <- preparar(expl)
  rep_b <- lapply(boot$remuestras, function(rb) {
    if (is.null(rb)) return(NULL)
    Wb <- pesos_bch(rb$z, rb$cl)
    a <- act_p[rb$ids]
    data.table(grupo = c(paste0("perfil_", 1:G), if (ncol(rb$z) > G) "ruido"),
               p = medias_bch(a$tiene_capital, Wb, a$invertible),
               p_todas = medias_bch(a$tiene_capital, Wb),
               l = medias_bch(a$log_capital, Wb, a$capital > 0),
               w = medias_bch(a$Watch, Wb))
  })
  rep_b <- rbindlist(rep_b)
  ic <- rep_b[, .(prop_con_capital_ic = sprintf("[%.4f; %.4f]", quantile(p, 0.025, na.rm = TRUE), quantile(p, 0.975, na.rm = TRUE)),
                  prop_con_capital_todas_ic = sprintf("[%.4f; %.4f]", quantile(p_todas, 0.025, na.rm = TRUE), quantile(p_todas, 0.975, na.rm = TRUE)),
                  n_remuestras_presencia_validas = sum(is.finite(p)),
                  n_remuestras_presencia_todas_validas = sum(is.finite(p_todas)),
                  media_log_capital_ic = sprintf("[%.3f; %.3f]", quantile(l, 0.025, na.rm = TRUE), quantile(l, 0.975, na.rm = TRUE)),
                  media_watch_ic = sprintf("[%.2f; %.2f]", quantile(w, 0.025, na.rm = TRUE), quantile(w, 0.975, na.rm = TRUE)),
                  n_remuestras = .N), by = grupo]
  cat("Los intervalos incorporan la reestimación de los perfiles en cada remuestra.\n")
}
res_expl <- analizar(expl, m0$z, cl, estados_expl, "mitad de exploración", referencia, ic)
guardar_tabla(res_expl$bch, "bch_exploracion", dir_salida)
guardar_tabla(res_expl$modal, "modal_exploracion", dir_salida)
guardar_tabla(res_expl$bch_presencia_todas, "bch_presencia_todas_exploracion", dir_salida)
if (!is.null(res_expl$muestra_presencia)) guardar_tabla(res_expl$muestra_presencia, "muestra_presencia_exploracion", dir_salida)

# --- Réplica en la confirmación ------------------------------------------------------
res_conf <- NULL
if (replicar_distales_en_confirmacion) {
  pred <- predict(m0, newdata = div$X_conf)
  estados_conf <- d[mitad == "confirmacion" & estado != "activa"]
  res_conf <- analizar(div$conf, pred$z, pred$classification, estados_conf,
                       "mitad de confirmación (clasificada con el modelo de exploración)", referencia)
  guardar_tabla(res_conf$bch, "bch_confirmacion", dir_salida)
  guardar_tabla(res_conf$modal, "modal_confirmacion", dir_salida)
  guardar_tabla(res_conf$bch_presencia_todas, "bch_presencia_todas_confirmacion", dir_salida)
  if (!is.null(res_conf$muestra_presencia)) guardar_tabla(res_conf$muestra_presencia, "muestra_presencia_confirmacion", dir_salida)
}

guardar(list(exploracion = res_expl, confirmacion = res_conf), "distales", dir_salida)
finalizar_ejecucion(dir_salida)
