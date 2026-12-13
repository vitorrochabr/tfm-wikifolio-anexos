# Extensao exploratoria do 11: todos os pares; H1/H2 operacionais apenas em G3.
preparar_distais <- function(d) {
  x <- data.table::copy(data.table::as.data.table(d))
  x[, capital := capital_corr]
  x[, tiene_capital := as.numeric(is.finite(capital) & capital > 0)]
  x[!is.finite(capital), tiene_capital := NA_real_]
  x[, log_capital := log(data.table::fifelse(is.finite(capital) & capital > 0, capital, NA_real_))]
  x
}

capturar_distal <- function(fun) {
  avisos <- character();erro <- NA_character_
  valor <- tryCatch(withCallingHandlers(fun(),warning=function(w) {
    avisos <<- c(avisos,conditionMessage(w));invokeRestart("muffleWarning")
  }),error=function(e) {erro <<- conditionMessage(e);NULL})
  list(valor=valor,avisos=unique(avisos),erro=erro)
}

calcular_bch_distal <- function(act,z,cl) {
  etiquetas <- c(paste0("perfil_",seq_len(ncol(z)-1L)),"ruido")
  ans <- capturar_distal(function() {
    W <- pesos_bch(z,cl)
    data.frame(grupo=etiquetas,
      prop_capital_certificado=medias_bch(act$tiene_capital,W,act$invertible),
      prop_capital_todas=medias_bch(act$tiene_capital,W),
      media_log_capital_positivo=medias_bch(act$log_capital,W,act$capital>0),
      media_watch=medias_bch(act$Watch,W))
  })
  if(is.null(ans$valor)) ans$valor <- data.frame(grupo=etiquetas,
    prop_capital_certificado=NA_real_,prop_capital_todas=NA_real_,
    media_log_capital_positivo=NA_real_,media_watch=NA_real_)
  ans$n_calibracion <- nrow(act)
  ans$n_certificados <- sum(act$invertible %in% TRUE)
  ans
}

resumir_intervalos_bch <- function(replicas) {
  tab <- data.table::rbindlist(replicas,fill=TRUE)
  metricas <- c("prop_capital_certificado","prop_capital_todas","media_log_capital_positivo","media_watch")
  filas <- list()
  for(gr in unique(tab$grupo)) for(v in metricas) {
    vals <- tab[[v]][tab$grupo==gr]
    buenos <- vals[is.finite(vals)]
    q <- if(length(buenos)) quantile(buenos,c(.025,.975),names=FALSE) else c(NA_real_,NA_real_)
    filas[[length(filas)+1L]] <- data.frame(grupo=gr,metrica=v,
      ic_inf=q[1],ic_sup=q[2],n_intentos=length(vals),n_validos=length(buenos),
      fuera_dominio=sum(if(grepl("^prop_",v)) buenos<0|buenos>1 else if(v=="media_watch") buenos<0 else rep(FALSE,length(buenos))))
  }
  do.call(rbind,filas)
}

tabla_modal_distal <- function(todos) {
  # Cuotas: sumas observadas de toda esta segunda etapa, incluido ruido/estados.
  total_capital <- sum(todos$capital[is.finite(todos$capital) & todos$capital>0])
  total_watch <- sum(todos$Watch[is.finite(todos$Watch) & todos$Watch>=0])
  out <- todos[, .(n=.N,n_certificados=sum(invertible %in% TRUE),
    n_capital_valido=sum(is.finite(capital)),
    n_capital_valido_certificado=sum(invertible %in% TRUE & is.finite(capital)),
    prop_capital_certificado=if(any(invertible %in% TRUE & is.finite(tiene_capital)))
      mean(tiene_capital[invertible %in% TRUE],na.rm=TRUE) else NA_real_,
    prop_capital_todas=if(any(is.finite(tiene_capital))) mean(tiene_capital,na.rm=TRUE) else NA_real_,
    n_con_capital=sum(tiene_capital,na.rm=TRUE),
    mediana_capital_positivo=if(any(is.finite(capital)&capital>0)) as.double(median(capital[is.finite(capital)&capital>0])) else NA_real_,
    media_log_capital_positivo=if(any(is.finite(log_capital))) mean(log_capital,na.rm=TRUE) else NA_real_,
    capital_total=sum(capital[is.finite(capital)&capital>0]),
    media_watch=if(any(is.finite(Watch))) mean(Watch,na.rm=TRUE) else NA_real_,
    # median(integer) puede devolver integer o double segun el grupo.
    mediana_watch=if(any(is.finite(Watch))) as.double(median(Watch,na.rm=TRUE)) else NA_real_,
    watch_total=sum(Watch[is.finite(Watch)&Watch>=0]),n_watch_valido=sum(is.finite(Watch))),by=grupo]
  out[, cuota_capital := if(total_capital>0) capital_total/total_capital else NA_real_]
  out[, cuota_watch := if(total_watch>0) watch_total/total_watch else NA_real_]
  out[, `:=`(denominador_capital=total_capital,denominador_watch=total_watch)]
  out
}

resumir_contrastes_distais <- function(contrastes) {
  p <- as.data.frame(summary(contrastes,infer=c(FALSE,TRUE),adjust="holm"))
  ic <- as.data.frame(confint(contrastes,adjust="bonferroni"))
  stopifnot(identical(as.character(p$contrast),as.character(ic$contrast)))
  inferior <- grep("LCL|lower",names(ic),value=TRUE)[1]
  superior <- grep("UCL|upper",names(ic),value=TRUE)[1]
  p$p_Holm <- p$p.value
  p$razon <- exp(p$estimate)
  p$razon_inf_Bonferroni <- exp(ic[[inferior]])
  p$razon_sup_Bonferroni <- exp(ic[[superior]])
  p$n_contrastes_familia <- nrow(p)
  p$Holm_no_cambia_p <- nrow(p)==1L
  p
}

hipoteses_distais <- function(em,referencia,perfiles) {
  if(is.null(perfiles)) return(list(pares=data.frame(),estado=data.frame()))
  niveles <- as.character(as.data.frame(em)$grupo)
  estado <- data.frame(hipotesis=names(perfiles),perfil=unname(perfiles),referencia=referencia,
    estado=ifelse(perfiles==referencia,"coincide_con_referencia_no_estimado",
      ifelse(perfiles %in% niveles,"estimable","perfil_ausente_en_modelo")))
  destinos <- unique(estado$perfil[estado$estado=="estimable"])
  if(!length(destinos)) return(list(pares=data.frame(),estado=estado))
  metodos <- lapply(destinos,function(p) as.numeric(niveles==p)-as.numeric(niveles==referencia))
  names(metodos) <- paste(destinos,"-",referencia)
  pares <- resumir_contrastes_distais(emmeans::contrast(em,method=metodos))
  pares$direccion <- "perfil de hipotesis / referencia fija"
  pares$hipotesis <- vapply(destinos,function(p) paste(estado$hipotesis[estado$perfil==p],collapse="/"),character(1))
  list(pares=pares,estado=estado)
}

ajustar_distal <- function(datos,variable,referencia,perfiles_hipotesis=NULL) {
  dat <- data.table::copy(datos[is.finite(Edad)])
  if(variable=="presencia_certificados") dat<-dat[invertible %in% TRUE & is.finite(tiene_capital)]
  if(variable=="presencia_todas") dat<-dat[is.finite(tiene_capital)]
  if(variable=="cuantia_positiva") dat<-dat[is.finite(log_capital) & tiene_capital==1]
  if(variable=="watch") dat<-dat[is.finite(Watch) & Watch>=0]
  grupos <- unique(as.character(dat$grupo))
  niveles <- c(referencia,setdiff(levels(datos$grupo),referencia))
  dat[, grupo := factor(as.character(grupo),levels=niveles[niveles %in% grupos])]
  motivo <- if(!nrow(dat)) "sin datos validos" else
    if(!referencia %in% grupos) "referencia fija ausente" else
    if(nlevels(dat$grupo)<2L) "menos de dos grupos" else
    if(grepl("^presencia",variable) && length(unique(dat$tiene_capital))<2L) "respuesta sin variacion" else NULL
  if(!is.null(motivo)) return(list(estado="no_estimable",motivo=motivo,n=nrow(dat),avisos=character()))
  ans <- capturar_distal(function() {
    m <- if(grepl("^presencia",variable)) glm(tiene_capital~grupo+Edad,family=binomial(),data=dat) else
      if(variable=="cuantia_positiva") lm(log_capital~grupo+Edad,data=dat) else
      MASS::glm.nb(Watch~grupo+Edad,data=dat)
    V <- sandwich::vcovCL(m,cluster=dat$gestor)
    coef_tab <- as.data.frame(lmtest::coeftest(m,vcov.=V))
    coef_tab$termino <- rownames(coef_tab)
    ci_coef <- lmtest::coefci(m,vcov.=V)
    coef_tab$razon <- exp(coef(m))
    coef_tab$razon_inf_95 <- exp(ci_coef[,1])
    coef_tab$razon_sup_95 <- exp(ci_coef[,2])
    em <- emmeans::emmeans(m,~grupo,vcov.=V)
    pares <- emmeans::contrast(em,method="pairwise",adjust="none")
    p <- resumir_contrastes_distais(pares)
    p$direccion <- "primer grupo / segundo grupo del contraste"
    hip <- hipoteses_distais(em,referencia,perfiles_hipotesis)
    # Evita serializar entornos locales; el model.frame queda guardado en m$model.
    environment(m$terms) <- globalenv()
    if(!is.null(m$formula)) environment(m$formula) <- globalenv()
    list(modelo=m,vcov=V,coeficientes=coef_tab,pares=p,hipotesis=hip,n=nrow(dat),
      n_gestores=length(unique(dat$gestor)),referencia=referencia,
      estado=if(inherits(m,"glm") && !isTRUE(m$converged)) "sin_convergencia" else "estimado",
      escala=if(grepl("^presencia",variable)) "odds ratio" else
        if(variable=="cuantia_positiva") "razon de medias geometricas" else "razon de recuentos esperados")
  })
  if(is.null(ans$valor)) return(list(estado="error",motivo=ans$erro,n=nrow(dat),avisos=ans$avisos))
  ans$valor$avisos <- ans$avisos
  ans$valor
}

analizar_distales_mitad <- function(act,z,cl,estados,G,referencia,perfiles_hipotesis=NULL) {
  act <- preparar_distais(act);estados <- preparar_distais(estados)
  stopifnot(nrow(act)==nrow(z),length(cl)==nrow(act),ncol(z)==G+1L)
  bch <- calcular_bch_distal(act,z,cl)
  act[, grupo := ifelse(cl==0L,"ruido",paste0("perfil_",cl))]
  estados[, grupo := as.character(estado)]
  cols <- c("grupo","gestor","Edad","capital","tiene_capital","log_capital","Watch","invertible")
  todos <- data.table::rbindlist(list(act[,..cols],estados[,..cols]),use.names=TRUE)
  modal <- tabla_modal_distal(todos)
  datos <- todos[grupo!="ruido"]
  niveles <- c(referencia,setdiff(c(paste0("perfil_",1:G),"volatilidad_nula","perdida_extrema"),referencia))
  datos[, grupo := factor(grupo,levels=niveles)]
  modelos <- lapply(c("presencia_certificados","presencia_todas","cuantia_positiva","watch"),
    function(v) ajustar_distal(datos,v,referencia,perfiles_hipotesis))
  names(modelos) <- c("presencia_certificados","presencia_todas","cuantia_positiva","watch")
  list(bch=bch,modal=modal,modelos=modelos,referencia=referencia,
    n_activas=nrow(act),n_estados=nrow(estados),n_ruido=sum(cl==0L),
    nota="BCH calibrado antes del filtro; modelos modales con edad, errores por gestor; todos los pares exploratorios")
}

exportar_distales <- function(r,carpeta) {
  dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)
  data.table::fwrite(r$bch$valor,file.path(carpeta,"BCH_PUNTOS.csv"),na="NA")
  data.table::fwrite(r$modal,file.path(carpeta,"MODAL_REPARTO_CAPITAL_ATENCION.csv"),na="NA")
  for(v in names(r$modelos)) {
    m<-r$modelos[[v]]
    if(!is.null(m$pares)) data.table::fwrite(m$pares,file.path(carpeta,paste0("PARES_",v,".csv")),na="NA")
    if(!is.null(m$coeficientes)) data.table::fwrite(m$coeficientes,file.path(carpeta,paste0("COEF_",v,".csv")),na="NA")
    if(!is.null(m$hipotesis) && nrow(m$hipotesis$pares))
      data.table::fwrite(m$hipotesis$pares,file.path(carpeta,paste0("HIPOTESIS_",v,".csv")),na="NA")
    if(!is.null(m$hipotesis) && nrow(m$hipotesis$estado))
      data.table::fwrite(m$hipotesis$estado,file.path(carpeta,paste0("ESTADO_HIPOTESIS_",v,".csv")),na="NA")
  }
}
