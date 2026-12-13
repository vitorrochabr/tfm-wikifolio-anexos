# Ampliacion posterior del 30/10/2026: solo G4 y G10.
# Se reutiliza sin cambios el motor ya probado y congelado de G3/G2/G7.
source("COMPLEMENTARES_2026-10-30/01_G2_G3_G7/00_motor.R", encoding = "UTF-8")
especificacion_base_G237 <- especificacion_complementaria
especificacion_complementaria <- function() {
  p <- especificacion_base_G237()
  p$G <- c(4L, 10L)
  p$naturaleza <- "exploracion posterior: ampliacion G4/G10 y reglas de seleccion"
  p$fecha <- "2026-10-30"
  p
}
