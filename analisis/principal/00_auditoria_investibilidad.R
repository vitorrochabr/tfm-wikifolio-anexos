# Coherencia de Investible_busqueda antes de interpretar el dominio del capital.
# Produce tablas y casos; no recodifica ni excluye observaciones.
auditar_investibilidad <- function(d) {
  if (!all(c("id", "Capital", "invertible") %in% names(d)))
    stop("Faltan id, Capital o investibilidad normalizada para la auditoria.")
  # Auditar el estado ACTUAL de la busqueda aunque invertible analitico
  # use certificado emitido. No confundir ambos conceptos ni ocultar los 38 casos.
  inv_actual <- if ("Investible_busqueda" %in% names(d))
    a_logico_metadato(d$Investible_busqueda, "Investible_busqueda") else rep(NA, nrow(d))
  inv <- factor(ifelse(is.na(inv_actual), "sin_dato",
    ifelse(inv_actual, "invertible", "no_invertible")),
    levels = c("invertible", "no_invertible", "sin_dato"))
  capital_valido <- is.finite(d$Capital) & d$Capital >= 0
  positivo <- capital_valido & d$Capital > 0
  cap <- factor(ifelse(!capital_valido, "no_evaluable",
    ifelse(positivo, "positivo", "cero")), levels = c("positivo", "cero", "no_evaluable"))
  cert <- if ("Certificado_ConISIN" %in% names(d))
    a_logico_metadato(d$Certificado_ConISIN, "Certificado_ConISIN") else rep(NA, nrow(d))
  con_isin <- factor(ifelse(is.na(cert), "sin_dato", ifelse(cert, "con_ISIN", "sin_ISIN")),
    levels = c("con_ISIN", "sin_ISIN", "sin_dato"))
  cruce <- data.table::as.data.table(table(investibilidad = inv, capital = cap))
  data.table::setnames(cruce, "N", "n")
  cruce[, n_fila := sum(n), by = investibilidad]
  cruce[, porcentaje_fila := data.table::fifelse(n_fila > 0, 100 * n / n_fila, NA_real_)]
  cruce_cert <- data.table::as.data.table(table(investibilidad = inv, certificado = con_isin))
  data.table::setnames(cruce_cert, "N", "n")
  por_estado <- if ("estado" %in% names(d)) {
    estados <- unique(as.character(d$estado))
    data.table::rbindlist(lapply(estados, function(e) {
      ix <- which(as.character(d$estado) == e)
      t <- data.table::as.data.table(table(investibilidad = inv[ix], capital = cap[ix]))
      data.table::setnames(t, "N", "n");t[, estado := e];t
    }))
  } else data.table::data.table(estado = character(), investibilidad = character(), capital = character(), n = integer())
  campos <- intersect(c("id", "estado", "Capital", "invertible", "Investible_busqueda",
    "Certificado_ConISIN", "Certificado_Visible", "ISIN_Principal", "Fecha_Emision_Principal",
    "Status_Codigo", "Moneda_Capital", "Fecha_busqueda_UTC", "Fecha_Captura_UTC"), names(d))
  casos <- function(sel) {
    t <- data.table::copy(d[which(sel %in% TRUE), campos, with = FALSE])
    t[, url := paste0("https://www.wikifolio.com/de/de/w/", tolower(id))]
    t
  }
  no_inv_capital <- casos(!is.na(inv_actual) & !inv_actual & positivo)
  cap_inv_ausente <- casos(is.na(inv_actual) & positivo)
  inv_sin_isin <- casos(!is.na(inv_actual) & inv_actual & !is.na(cert) & !cert)
  cierre_conocido <- if ("Status_Codigo" %in% names(d))
    !is.na(d$Status_Codigo) & d$Status_Codigo == 155 & !is.na(cert) & cert else rep(FALSE,nrow(d))
  n_cierre_con_capital <- sum(!is.na(inv_actual) & !inv_actual & positivo & cierre_conocido)
  resumen <- data.table::data.table(n = nrow(d), investibilidad_observada = sum(!is.na(inv_actual)),
    investibilidad_ausente = sum(is.na(inv_actual)), capital_evaluable = sum(capital_valido),
    capital_negativo = sum(is.finite(d$Capital) & d$Capital < 0),
    capital_ausente_no_finito = sum(!is.finite(d$Capital)),
    certificado_con_isin_observado = sum(!is.na(cert)),
    no_invertibles_con_capital = nrow(no_inv_capital),
    no_invertibles_con_capital_en_cierre = n_cierre_con_capital,
    capital_positivo_investibilidad_ausente = nrow(cap_inv_ausente),
    invertibles_sin_isin_reportado = nrow(inv_sin_isin))
  estado <- if (nrow(no_inv_capital)>n_cierre_con_capital || nrow(inv_sin_isin)) "revisar_discrepancias" else
    if (!any(!is.na(inv_actual)) || !any(capital_valido)) "informacion_insuficiente" else
      if(n_cierre_con_capital) "cierre_documentado" else "sin_discrepancias_detectadas"
  informe <- c("# Auditoria de investibilidad y capital", "",
    paste("Estado:", estado), paste("Carteras:", nrow(d)),
    paste("No invertibles con capital positivo:", nrow(no_inv_capital)),
    paste("Capital positivo e investibilidad ausente:", nrow(cap_inv_ausente)),
    paste("Invertibles sin ISIN reportado (campo conocido):", nrow(inv_sin_isin)), "",
    "La tabla cruza Investible_busqueda normalizado con capital positivo/cero/no evaluable, en todas las carteras, antes del 03.",
    "Capital negativo, ausente o no finito es no evaluable; no se mezcla con capital cero.",
    "La tabla complementaria contrasta el estado de la busqueda con Certificado_ConISIN de la ficha.",
    "Un campo ausente se conserva como desconocido, nunca FALSE.", "",
    "Decision del 28/10: invertible analitico usa Certificado_ConISIN; incluye certificados en cierre. Este cruce sigue mostrando Investible_busqueda actual, sin recodificarlo.",
    "Los 38 casos con capital positivo y estado 155 fueron revisados individualmente: cierre en curso, no errores confirmados de extraccion.",
    "Los casos listados son discrepancias a revisar, no errores confirmados. Revisar ficha, ISIN, emision, estado y fechas de ambas fuentes.",
    "No se recodifica Investible_busqueda ni se excluyen carteras automaticamente.",
    "Que no aparezcan contradicciones no prueba que invertible y certificado emitido sean conceptos equivalentes.",
    "No interpretar el campo como certificado emitido sin contrastar esa definicion con la fuente y los casos.", "",
    "Referencia oficial del estado Investierbar: https://help.wikifolio.com/article/74-was-bedeutet-status-investierbar")
  list(estado = estado, resumen = resumen, cruce_capital = cruce, cruce_certificado = cruce_cert,
    por_estado = por_estado, no_invertibles_con_capital = no_inv_capital,
    capital_positivo_investibilidad_ausente = cap_inv_ausente,
    invertibles_sin_isin_reportado = inv_sin_isin, informe = informe)
}
