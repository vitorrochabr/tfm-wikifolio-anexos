configurar_colecta <- function(raiz) {
  base <- dirname(raiz)
  list(raiz=raiz, base=base,
    campana=file.path(base,"datos","recolecta_2026-10-28"),
    fecha_corte=as.Date("2026-10-28"), fecha_creacion_max=as.Date("2023-10-28"),
    zona_horaria="Europe/Budapest",
    universo_anterior=file.path(base,"datos","datos.csv"),
    url_busca="https://www.wikifolio.com/api/extendedsearch",
    url_cartera="https://www.wikifolio.com/de/de/w/%s",
    pais="de", intervalo_minimo=0, timeout=40, limite_busca=100L,
    semilla_piloto=20010535L, n_piloto=40L,
    user_agent="TFM academic collection - public Wikifolio research",
    max_errores_consecutivos=5L)
}
