# ==============================================================================
# 12_riesgo_rentabilidad.R
# Relación entre riesgo y rentabilidad compuesta (3.9.4), en las carteras
# activas y sin usar los perfiles: primero en la exploración y después en la
# confirmación. x = V_3y; y = P_3y y, como sensibilidad aproximada,
# y = P_3y + V_3y^2 / 2.
# Se aplica la prueba de las dos rectas con el código original de Simonsohn
# (2018), que elige el punto de corte con el procedimiento "Robin Hood" y usa
# errores robustos a la heterocedasticidad. Con ese mismo punto de corte se
# repite la regresión con errores agrupados por gestor.
# Una U invertida exige una primera pendiente positiva y una segunda negativa,
# ambas con evidencia; el punto de corte no estima el máximo.
# ==============================================================================
source("00_configuracion.R"); source("00_funciones.R")
comprobar_paquetes()
suppressPackageStartupMessages({library(data.table); library(sandwich); library(lmtest);
  library(mgcv); library(ggplot2)})
dir_salida <- iniciar_ejecucion("12_riesgo_rentabilidad")

div <- ultimo_resultado("03_division_y_transformacion", "division.rds")
if (requireNamespace("statuser", quietly = TRUE)) {
  twolines_fn <- statuser::twolines
  cat("Prueba de las dos rectas: paquete statuser", as.character(packageVersion("statuser")), "\n")
} else if (file.exists(ruta_twolines)) {
  entorno_tl <- new.env()
  sys.source(ruta_twolines, envir = entorno_tl)
  twolines_fn <- entorno_tl$twolines
  cat("Prueba de las dos rectas: código original en", ruta_twolines, "\n")
} else {
  stop("No se encontro el codigo original de twolines. No se sustituira por otro metodo.")
}

dos_rectas <- function(dat, y, etiqueta) {
  titulo(paste("Dos rectas:", etiqueta))
  dat <- dat[is.finite(get(y)) & is.finite(V_3y)]
  dat[, yy := get(y)]
  cat("Carteras:", nrow(dat), "\n")
  print(summary(dat[, .(V_3y, yy)]))
  if (nrow(dat) < 20L || length(unique(dat$V_3y)) < 4L) stop("Datos insuficientes para la prueba de las dos rectas.")
  gam_fit <- gam(yy ~ s(V_3y, k = min(10,length(unique(dat$V_3y)))), data = dat)
  print(summary(gam_fit))
  rejilla <- data.table(V_3y = seq(min(dat$V_3y), max(dat$V_3y), length.out = 500))
  pr <- predict(gam_fit, rejilla, se.fit = TRUE)
  rejilla[, ajuste := pr$fit][, ee := pr$se.fit]
  r <- NULL
  if (!is.null(twolines_fn)) {
    png_tl <- file.path(dir_salida, paste0("twolines_", gsub("[^a-z0-9]", "_", tolower(etiqueta)), ".png"))
    r <- twolines_fn(yy ~ V_3y, data = as.data.frame(dat[, .(yy, V_3y)]),
                     quiet = TRUE, graph = 0)
  }
  if (!is.null(r)) {
    cat("\nPrueba original de las dos rectas (errores robustos HC3):\n")
    print(data.table(pendiente_1 = r$b1, z_1 = r$z1, p_1 = r$p1,
                     pendiente_2 = r$b2, z_2 = r$z2, p_2 = r$p2,
                     forma_significativa = r$u.sig, punto_corte = unname(r$xc)))
    if (nzchar(r$msg)) cat("Mensaje de la prueba:", r$msg, "\n")
    corte <- unname(r$xc)
    cat("Punto de corte de la prueba original (Robin Hood):", round(corte, 4), "\n")
  } else stop("La prueba original no produjo un resultado; no se usa una aproximacion alternativa.")
  if(length(corte)!=1L || !is.finite(corte)) stop("Punto de corte no valido.")
  cat("\nRegresión de las dos rectas con ese punto de corte y errores agrupados por gestor:\n")
  dat[, bajo := pmin(V_3y - corte, 0)][, alto := pmax(V_3y - corte, 0)][, tramo_alto := as.numeric(V_3y >= corte)]
  lm2 <- lm(yy ~ bajo + alto + tramo_alto, data = dat)
  V <- vcovCL(lm2, cluster = ~ gestor)
  ct <- coeftest(lm2, vcov. = V)
  print(ct)
  b1 <- ct["bajo", ]; b2 <- ct["alto", ]
  forma <- if (b1[1] > 0 && b1[4] < 0.05 && b2[1] < 0 && b2[4] < 0.05) "U invertida (pendientes de signo opuesto, ambas con p < 0,05)" else
    if (b1[1] > 0 && b2[1] > 0 && b2[1] < b1[1]) "creciente, más despacio por encima del corte (descriptivo)" else
      "otra forma; véanse las pendientes"
  cat("\nLectura:", forma, "\n")
  cat("Carteras por encima del punto de corte:", sum(dat$V_3y >= corte),
      sprintf("(%.2f %%)\n", 100 * mean(dat$V_3y >= corte)))
  cat("\nAtención y capital por tramo (descriptivo, conexión con H1):\n")
  print(dat[, .(n = .N, prop_con_capital = mean(capital_corr > 0, na.rm = TRUE),
                media_watch = mean(Watch, na.rm = TRUE),
                mediana_watch = as.double(median(Watch, na.rm = TRUE))),
            by = .(tramo = fifelse(V_3y >= corte, "por encima del corte", "por debajo del corte"))])
  fig <- ggplot(dat, aes(V_3y, yy)) +
    geom_point(alpha = 0.08, size = 0.6) +
    geom_line(data = rejilla, aes(V_3y, ajuste), colour = "steelblue", linewidth = 1) +
    geom_vline(xintercept = corte, linetype = 2) +
    labs(x = "Volatilidad a 3 años", y = ifelse(y == "P_3y", "Rendimiento a 3 años",
                                                 "Rendimiento a 3 años + V_3y^2/2")) +
    theme_minimal()
  guardar_figura(fig, paste0("dos_rectas_", gsub("[^a-z0-9]", "_", tolower(etiqueta))), dir_salida)
  list(corte = corte, coeficientes = ct, forma = forma)
}

res <- list()
for (mitad_i in c("exploracion", "confirmacion")) {
  dat <- copy(if (mitad_i == "exploracion") div$expl else div$conf)
  dat[, P_3y_ajustado := P_3y + V_3y^2 / 2]
  res[[paste(mitad_i, "P_3y")]] <- dos_rectas(dat, "P_3y", paste(mitad_i, "rendimiento publicado"))
  res[[paste(mitad_i, "ajustado")]] <- dos_rectas(dat, "P_3y_ajustado",
                                                  paste(mitad_i, "rendimiento mas varianza media"))
}

guardar(res, "riesgo_rentabilidad", dir_salida)
finalizar_ejecucion(dir_salida)
