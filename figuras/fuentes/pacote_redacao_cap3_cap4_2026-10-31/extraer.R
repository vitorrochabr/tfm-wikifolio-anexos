# Paquete de redaccion: solo objetos guardados, algebra y estadisticas descriptivas.
# No se llama a Mclust, lm, glm, gam ni se repite ningun bootstrap.
Sys.setlocale("LC_CTYPE","English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
source("00_funciones.R",encoding="UTF-8")
suppressPackageStartupMessages(library(data.table))
out<-"../../figuras/fuentes/pacote_redacao_cap3_cap4_2026-10-31"
dir.create(file.path(out,"CSV"),recursive=TRUE,showWarnings=FALSE)
stopifnot(!file.exists(file.path(out,"EXTRACCION_COMPLETA.rds")))
runs<-c(`03`="resultados/03_division_y_transformacion/20261029_020135663934_continuidad_sin_reestimacion",
 `04`="resultados/04_lpa_exploracion/20261029_103248083487",
 `06`="resultados/06_estabilidad_bootstrap/20261029_125536355747",
 `09`="resultados/09_multiverso/20261029_201639058166",
 `10`="resultados/10_descripcion_perfiles/20261030_121819536756",
 `11`="resultados/11_variables_distales/20261030_123213909342",
 `12`="resultados/12_riesgo_rentabilidad/20261030_123255711819")
files<-unlist(lapply(runs,function(p) list.files(p,full.names=TRUE,recursive=TRUE)),use.names=FALSE)
hash<-tools::md5sum(files);firma<-firma_entradas()
csv<-function(x,nombre) {
 x<-as.data.table(copy(x))
 for(j in names(x)) if(is.double(x[[j]]) && !inherits(x[[j]],"Date")) {
   original<-x[[j]];v<-sprintf("%.17g",original);v[is.na(original)]<-NA_character_;set(x,j=j,value=v)
 }
 fwrite(x,file.path(out,"CSV",paste0(nombre,".csv")),na="NA")
}
div<-readRDS(file.path(runs[["03"]],"division.rds"))
lpa<-readRDS(file.path(runs[["04"]],"lpa_exploracion.rds"))
per<-readRDS(file.path(runs[["10"]],"perfiles.rds"))
dis<-readRDS(file.path(runs[["11"]],"distales.rds"))
risk<-readRDS(file.path(runs[["12"]],"riesgo_rentabilidad.rds"))
multi<-readRDS(file.path(runs[["09"]],"multiverso.rds"))
X<-div$X_expl;m9<-lpa$modelo;m3<-lpa$modelos[["3"]]
stopifnot(nrow(X)==12333L,m9$G==9L,m3$G==3L,isTRUE(all.equal(m9$data,X)),isTRUE(all.equal(m3$data,X)))

# 1. G9 filas / G3 columnas, mismo universo y ruido explicito.
ct<-table(factor(m9$classification,levels=c(1:9,0)),factor(m3$classification,levels=c(1:3,0)))
colnames(ct)<-c("G3_perfil_1","G3_perfil_2","G3_perfil_3","G3_ruido")
rownames(ct)<-c(paste0("perfil_",1:9),"ruido_G9")
tabct<-data.frame(perfil_G9=rownames(ct)[1:9],as.data.frame.matrix(ct[1:9,,drop=FALSE]),check.names=FALSE)
pc<-100*sweep(ct[1:9,,drop=FALSE],1,rowSums(ct[1:9,,drop=FALSE]),"/")
tabpc<-data.frame(perfil_G9=rownames(pc),as.data.frame.matrix(pc),check.names=FALSE)
maj<-max.col(ct[1:9,,drop=FALSE],ties.method="first")
mayoria<-data.frame(perfil_G9=1:9,n=rowSums(ct[1:9,,drop=FALSE]),
 destino_G3=c("perfil_1","perfil_2","perfil_3","ruido")[maj],
 n_destino=ct[cbind(1:9,maj)],porcentaje=pc[cbind(1:9,maj)],mayoria_absoluta=pc[cbind(1:9,maj)]>50)
stopifnot(sum(ct)==12333L,sum(ct[1:9,])==12310L,max(abs(rowSums(pc)-100))<1e-10)
csv(tabct,"01_G9_filas_G3_columnas_conteos");csv(tabpc,"01_G9_filas_G3_columnas_porcentajes")
csv(mayoria,"01_destino_mayoritario_G9_G3")
csv(data.frame(perfil_G9=rownames(ct),as.data.frame.matrix(ct),check.names=FALSE),"01_cruzada_completa_con_ruido_G9")

# 2/3. Reconstruccion determinista de LA MISMA SVD que el 10 no serializo.
sv<-svd(X);J<-sv$u%*%diag(sv$d);H<-sv$v%*%diag(sv$d)
inercia<-sv$d^2/sum(sv$d^2);cent<-per$centroides
cp<-cent%*%sv$v
qh<-H^2/rowSums(H^2);qc<-cp^2/rowSums(cp^2)
factor_h<-.9*max(abs(J[,1:2]))/max(abs(H[,1:2]))
stopifnot(max(abs(J%*%t(sv$v)-X))<1e-10,
 identical(round(100*inercia,2),c(63.61,23.66,10.13,2.6)),
 identical(round(rowSums(qh[,1:2]),3),c(.914,.903,.943,.730)),signif(factor_h,4)==.09042)
log_cent<-matrix(c(1.476,-2.401,-.219,.348,1.375,-.846,-3.010,.470,-1.044,-.346,-.635,.179,.518,-.042,1.573,.630,-4.869,1.229),9,2,byrow=TRUE)
stopifnot(isTRUE(all.equal(unname(round(cp[,1:2],3)),log_cent)))
nombres_es<-c(P_3y="Rendimiento",V_3y="Volatilidad",Drawdown="Pérdida máxima",BetaSP="Beta")
cal_ind<-data.frame(indicador=colnames(X),etiqueta=unname(nombres_es[colnames(X)]),
 calidad_eje_1=qh[,1],calidad_eje_2=qh[,2],calidad_plano_1_2=rowSums(qh[,1:2]))
cal_cen<-data.frame(perfil=rownames(cent),calidad_eje_1=qc[,1],calidad_eje_2=qc[,2],
 calidad_plano_1_2=rowSums(qc[,1:2]),norma_centro=sum(0)+rowSums(cent^2))
csv(cal_ind,"02_HJ_calidad_indicadores");csv(cal_cen,"02_HJ_calidad_centroides_suplementarios")
csv(data.frame(dimension=1:4,valor_singular=sv$d,inercia=inercia),"02_HJ_inercia_valores_singulares")
csv(data.frame(perfil=rownames(cent),cp,check.names=FALSE),"02_HJ_coordenadas_centroides_4D")
csv(data.frame(indicador=colnames(X),sv$v,check.names=FALSE),"02_HJ_matriz_V")
set.seed(semilla_kmedias);idx<-sample(nrow(J),5000)
puntos<-data.table(d1=J[idx,1],d2=J[idx,2],perfil=per$asignacion$perfil[idx],fila_original=idx)
flechas<-data.table(indicador=colnames(X),etiqueta=unname(nombres_es[colnames(X)]),d1=factor_h*H[,1],d2=factor_h*H[,2])
centros<-data.table(perfil=rownames(cent),d1=cp[,1],d2=cp[,2],numero=as.character(1:9))
csv(puntos,"03_HJ_muestra_original_5000");csv(flechas,"03_HJ_vectores_factor_original");csv(centros,"03_HJ_centros")
saveRDS(list(J=J,H=H,V=sv$v,d=sv$d,inercia=inercia,factor_h=factor_h,
 puntos=puntos,flechas=flechas,centros=centros,cal_ind=cal_ind,cal_cen=cal_cen,
 nota="SVD reconstruida con X original, mismo svd(), comprobada con registro original; no nuevo modelo"),
 file.path(out,"HJ_MISMA_DESCOMPOSICION_RECONSTRUIDA.rds"))
cat("Items 1 y 2: cruzadas y calidad HJ exportadas.\n")

# 4. Puntos guardados y recuperacion de precision de IC desde replicas guardadas.
bootstrap<-readRDS(file.path(runs[["06"]],"bootstrap.rds"))
act<-copy(div$expl);act[,tiene_capital:=as.numeric(capital_corr>0)]
act[,log_capital:=log(fifelse(is.finite(capital_corr)&capital_corr>0,capital_corr,NA_real_))]
replicas<-lapply(seq_along(bootstrap$remuestras),function(b) {
 rb<-bootstrap$remuestras[[b]];if(is.null(rb)) return(NULL)
 W<-pesos_bch(rb$z,rb$cl);a<-act[rb$ids]
 data.table(replica=b,grupo=c(paste0("perfil_",1:9),"ruido"),
  presencia=medias_bch(a$tiene_capital,W,a$invertible),
  log_capital=medias_bch(a$log_capital,W,a$capital_corr>0),watch=medias_bch(a$Watch,W))
})
rep_bch<-rbindlist(replicas)
ci<-rep_bch[,.(presencia_ic_inf=quantile(presencia,.025,na.rm=TRUE),presencia_ic_sup=quantile(presencia,.975,na.rm=TRUE),
 log_capital_ic_inf=quantile(log_capital,.025,na.rm=TRUE),log_capital_ic_sup=quantile(log_capital,.975,na.rm=TRUE),
 watch_ic_inf=quantile(watch,.025,na.rm=TRUE),watch_ic_sup=quantile(watch,.975,na.rm=TRUE),
 n_replicas_presencia=sum(is.finite(presencia)),n_replicas_watch=sum(is.finite(watch))),by=grupo]
bc<-copy(dis$exploracion$bch)
cc<-ci[match(bc$grupo,ci$grupo)]
stopifnot(identical(sprintf("[%.4f; %.4f]",cc$presencia_ic_inf,cc$presencia_ic_sup),bc$prop_con_capital_ic),
 identical(sprintf("[%.3f; %.3f]",cc$log_capital_ic_inf,cc$log_capital_ic_sup),bc$media_log_capital_ic),
 identical(sprintf("[%.2f; %.2f]",cc$watch_ic_inf,cc$watch_ic_sup),bc$media_watch_ic))
modal<-copy(dis$exploracion$modal)
tabla4<-merge(data.table(grupo=bc$grupo,tipo="BCH sin covariables",
 proporcion_capital_certificados=bc$prop_con_capital,capital_geometrico_positivo=exp(bc$media_log_capital),
 media_watch=bc$media_watch),ci,by="grupo",sort=FALSE)
tabla4[,`:=`(capital_geometrico_ic_inf=exp(log_capital_ic_inf),capital_geometrico_ic_sup=exp(log_capital_ic_sup))]
est<-modal[grupo %in% c("volatilidad_nula","perdida_extrema")]
obs<-data.table(grupo=est$grupo,tipo="Estado observado; sin correccion BCH",proporcion_capital_certificados=est$prop_con_capital,
 capital_geometrico_positivo=exp(est$media_log_capital),media_watch=est$media_watch)
tabla4<-rbindlist(list(tabla4,obs),fill=TRUE)
tabla4[,es_ruido:=grupo=="ruido"]
tabla4[,fuera_dominio:=is.finite(proporcion_capital_certificados)&(proporcion_capital_certificados<0|proporcion_capital_certificados>1)|
 is.finite(presencia_ic_inf)&presencia_ic_inf<0|is.finite(presencia_ic_sup)&presencia_ic_sup>1|
 is.finite(media_watch)&media_watch<0|is.finite(watch_ic_inf)&watch_ic_inf<0|is.finite(watch_ic_sup)&watch_ic_sup<0]
tabla4[,`:=`(presencia_pct=100*proporcion_capital_certificados,presencia_ic_inf_pct=100*presencia_ic_inf,presencia_ic_sup_pct=100*presencia_ic_sup)]
csv(tabla4,"04_segunda_etapa_principal_BCH_y_estados");csv(rep_bch,"04_replicas_BCH_precision_completa")
modal[,capital_geometrico_positivo:=exp(media_log_capital)];csv(modal,"04_modal_principal_sin_covariables")
csv(tabla4[fuera_dominio==TRUE],"04_estimaciones_limites_fuera_dominio")
for(v in c("presencia","presencia_todas_sensibilidad","cuantia","watch")) {
 if(!is.null(dis$exploracion[[v]]$hipotesis)) csv(dis$exploracion[[v]]$hipotesis,paste0("04_hipotesis_modelo_edad_",v))
 if(!is.null(dis$exploracion[[v]]$pares)) csv(dis$exploracion[[v]]$pares,paste0("04_todos_pares_modelo_edad_",v))
}
cat("Item 4: puntos e IC BCH recuperados de replicas existentes.\n")

# 5. Cortes y dos rectas: solo coeficientes guardados; GAM no serializado.
riskdat<-list();riesgo_tab<-list();lineas<-list()
for(nombre in names(risk)) {
 mitad<-strsplit(nombre," ",fixed=TRUE)[[1]][1];ajustado<-grepl("ajustado",nombre)
 d<-copy(if(mitad=="exploracion") div$expl else div$conf)
 d[,yy:=if(ajustado) P_3y+V_3y^2/2 else P_3y]
 corte<-risk[[nombre]]$corte;coef<-risk[[nombre]]$coeficientes[,1]
 d[,tramo:=ifelse(V_3y>=corte,"Igual o superior al corte","Inferior al corte")]
 t<-d[,.(n=.N,n_capital_valido=sum(is.finite(capital_corr)),n_capital_positivo=sum(capital_corr>0,na.rm=TRUE),
  proporcion_capital=mean(capital_corr>0,na.rm=TRUE),mediana_watch=as.double(median(Watch,na.rm=TRUE))),by=tramo]
 t[,`:=`(analisis=nombre,mitad=mitad,corte=corte,porcentaje=100*n/nrow(d),proporcion_capital_pct=100*proporcion_capital)]
 riesgo_tab[[nombre]]<-t
 # Segmentos de las rectas, reconstruidos de coeficientes; sin lm().
 x1<-seq(min(d$V_3y),corte,length.out=300)
 x2<-seq(corte,max(d$V_3y),length.out=300)
 lineas[[nombre]]<-data.table(analisis=nombre,V_3y=c(x1,x2),
 ajuste=c(coef["(Intercept)"]+coef["bajo"]*(x1-corte),
  coef["(Intercept)"]+coef["tramo_alto"]+coef["alto"]*(x2-corte)),
 segmento=rep(c("Inferior al corte","Igual o superior al corte"),each=300))
 riskdat[[nombre]]<-list(datos=d[,.(V_3y,yy)],corte=corte,coef=coef,ajustado=ajustado,mitad=mitad)
}
rt<-rbindlist(riesgo_tab);csv(rt,"05_riesgo_capital_atencion_por_tramo");csv(rbindlist(lineas),"05_dos_rectas_coeficientes_guardados")

# 6. BIC, perfiles y multiverso: resultados originales sin cambios.
csv(lpa$tabla,"06_criterios_por_G_originales")
bic<-as.data.table(as.table(lpa$rejilla$bic));setnames(bic,c("G","modelo","BIC"));bic[,G:=as.integer(as.character(G))]
csv(bic,"06_BIC_14_modelos_10_G");csv(per$tabla_centroides,"06_centroides_IC_bootstrap_originales")
mult<-copy(multi);mult[,especificacion:=paste(indicadores,ifelse(ruido,"Con ruido","Sin ruido"),
 ifelse(unidad=="todas","Todas las carteras","Una por gestor"),sep=" | ")]
extra<-fread(file.path(runs[["09"]],"sensibilidad_sin_Drawdown_resumen.csv"))
csv(mult,"06_multiverso_original_siete_alternativas_y_principal");csv(extra,"06_sin_Drawdown_adicional")

# 7. Versiones de los registros historicos, no de las instalaciones actuales.
sesiones<-lapply(runs,function(p) readLines(file.path(p,"sessionInfo.txt"),warn=FALSE))
paquetes<-c("mclust","clustvarsel","MASS","sandwich","lmtest","emmeans","mgcv","statuser","data.table","ggplot2")
versiones<-list()
for(s in names(sesiones)) {
 txt<-paste(sesiones[[s]],collapse=" ")
 versiones[[length(versiones)+1L]]<-data.frame(script=s,paquete="R",version=sub("^R version ([^ ]+).*","\\1",sesiones[[s]][1]),fuente=file.path(runs[[s]],"sessionInfo.txt"))
 for(p in paquetes) {
  patron<-paste0("(?<![[:alnum:]_.])",gsub(".","\\.",p,fixed=TRUE),"_([^[:space:]]+)")
  hit<-regmatches(txt,regexpr(patron,txt,perl=TRUE))
  if(length(hit)&&nzchar(hit)) versiones[[length(versiones)+1L]]<-data.frame(script=s,paquete=p,version=sub(paste0("^",p,"_"),"",hit),fuente=file.path(runs[[s]],"sessionInfo.txt"))
 }
}
vers<-rbindlist(versiones);csv(vers,"07_versiones_por_ejecucion_sessionInfo")
resvers<-vers[,.(version=paste(unique(version),collapse=" / "),ejecuciones=paste(script,collapse=", ")),by=paquete]
log12<-readLines(file.path(runs[["12"]],"registro.txt"),warn=FALSE,encoding="UTF-8")
if(!"statuser" %in% resvers$paquete) resvers<-rbind(resvers,data.table(paquete="statuser",version="No usado como paquete; fuente vendorizada 0.3.1",ejecuciones="12; registro y encabezado del archivo externo"))
csv(resvers,"07_T310_versiones_resumen")
stopifnot(any(vapply(vers[paquete=="MASS",unique(version)],
 function(v) isTRUE(packageVersion("MASS")==package_version(v)),logical(1))))
writeLines(as.character(toBibtex(citation("MASS"))),file.path(out,"MASS_citation.bib"))

# 8. Semillas base y valores derivados efectivos; no incluye fixtures de prueba.
sem<-list()
agregar<-function(script,uso,base,indices=0L,regla="set.seed(valor)") {
 sem[[length(sem)+1L]]<<-data.frame(script=script,uso=uso,semilla_base=base,indice=indices,
  semilla_efectiva=base+indices,regla=regla)
}
agregar("02_validacion_extraccion.R","Seleccion de 30 fichas aleatorias",semilla_validacion)
agregar("03_division_y_transformacion.R","Division por gestor",semilla_division)
agregar("03_division_y_transformacion.R / 00_clustvarsel.R","Comprobacion clustvarsel",semilla_clustvarsel)
agregar("04_lpa_exploracion.R / 00_funciones.R","MCD de exploracion",semilla_em)
agregar("04_lpa_exploracion.R","Subconjuntos de las 20 partidas",semilla_em,1:20)
agregar("05_blrt.R","Un flujo RNG para todas las comparaciones BLRT",semilla_em)
agregar("06_estabilidad_bootstrap.R","Sorteo de gestores e inicializacion en cada remuestra",semilla_bootstrap,1:100)
agregar("07_kmedias.R","K-medias, nstart=50",semilla_kmedias)
for(uso in c("Reestimacion G fijo","Grade completa de confirmacion")) agregar("08_confirmacion.R",uso,semilla_em,1:20)
agregar("09_multiverso.R","Seleccion de una cartera por gestor",semilla_multiverso)
for(sp in c("4 indicadores, con ruido, una cartera por gestor","4+P1y, con ruido, todas",
 "4+P1y, con ruido, una cartera por gestor","sin Drawdown adicional"))
 agregar("09_multiverso.R",paste("MCD:",sp),semilla_em)
for(i in 1:7) agregar("09_multiverso.R",paste("20 partidas, alternativa",i),semilla_em,1:20)
agregar("09_multiverso.R","20 partidas sin Drawdown, adicional",semilla_em,1:20)
agregar("10_descripcion_perfiles.R","Muestra grafica HJ de 5000 carteras",semilla_kmedias)
for(g in c(2L,3L,4L,7L,10L)) {
 for(uso in c("20 partidas de exploracion","20 partidas en mitad reutilizada")) agregar(paste0("Complementares G",g),uso,semilla_em,1:20)
 agregar(paste0("Complementares G",g),"100 remuestras por gestor e inicializacion",semilla_bootstrap,1:100)
}
semillas<-rbindlist(sem);csv(semillas,"08_semillas_todos_valores_efectivos")
sem_res<-semillas[,.(base=unique(semilla_base),minimo=min(semilla_efectiva),maximo=max(semilla_efectiva),n_valores=.N),by=.(script,uso)]
csv(sem_res,"08_semillas_resumen_anexo")

# G3 distal: solo leer si ya existen resultados completos; no ejecutar el 04.
distal3<-"COMPLEMENTARES_2026-10-30/03_Capital_atencao/resultados"
g3_listo<-file.exists(file.path(distal3,"G3","EXPLORACION.rds")) && file.exists(file.path(distal3,"G3","MITAD_REUTILIZADA.rds"))
if(g3_listo) {
 for(mitad in c("exploracion","mitad_reutilizada")) {
  rr<-readRDS(file.path(distal3,"G3",if(mitad=="exploracion") "EXPLORACION.rds" else "MITAD_REUTILIZADA.rds"))
  csv(rr$bch$valor,paste0("09_G3_BCH_",mitad));csv(rr$modal,paste0("09_G3_modal_",mitad))
  for(v in names(rr$modelos)) if(!is.null(rr$modelos[[v]]$hipotesis)) {
   if(nrow(rr$modelos[[v]]$hipotesis$pares)) csv(rr$modelos[[v]]$hipotesis$pares,paste0("09_G3_H1_",mitad,"_",v))
  }
 }
 icfile<-file.path(distal3,"G3/exploracion/BCH_PUNTOS_CON_INTERVALOS.csv")
 if(file.exists(icfile)) csv(fread(icfile),"09_G3_BCH_con_intervalos_exploracion")
}
stopifnot(identical(hash,tools::md5sum(files)),identical(firma,firma_entradas()))
csv(data.frame(archivo=names(hash),md5=unname(hash)),"00_fuentes_hash_antes_despues_iguales")
paquete<-list(out=out,runs=runs,mayoria=mayoria,cruzada=tabct,cruzada_pct=tabpc,cal_ind=cal_ind,cal_cen=cal_cen,
 inercia=inercia,factor_h=factor_h,tabla4=tabla4,modal=modal,rt=rt,riskdat=riskdat,lineas=lineas,
 bic=bic,centroides=per$tabla_centroides,cent_z=cent,multiverso=mult,sin_Drawdown=extra,
 versiones=resvers,semillas=sem_res,g3_distal_listo=g3_listo,fuentes_intactas=TRUE,
 GAM_guardado=FALSE,modelo_reestimado=FALSE)
saveRDS(paquete,file.path(out,"EXTRACCION_COMPLETA.rds"))
jsonlite::write_json(paquete[c("mayoria","cal_ind","cal_cen","inercia","factor_h","tabla4","modal","rt","versiones","semillas","g3_distal_listo","fuentes_intactas","GAM_guardado","modelo_reestimado")],
 file.path(out,"RESUMEN_DATOS.json"),pretty=TRUE,auto_unbox=TRUE,digits=16)
cat("Extraccion terminada. G3 distal listo:",g3_listo,". Fuentes intactas.\n")
