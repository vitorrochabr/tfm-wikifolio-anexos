# Presentacion exclusivamente: datos, centroides, IC, SVD, elipses y coeficientes guardados.
Sys.setlocale("LC_CTYPE","English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
suppressPackageStartupMessages({library(data.table);library(ggplot2);library(grid)})
out <- "../../figuras/fuentes/figuras_cap4_16cm_2026-11-02"
prev <- "../../figuras/fuentes/pacote_redacao_cap3_cap4_2026-10-31"
dir.create(file.path(out,"PDF"),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,"PNG"),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,"QA"),recursive=TRUE,showWarnings=FALSE)
fuentes <- c(file.path(prev,c("EXTRACCION_COMPLETA.rds","HJ_MISMA_DESCOMPOSICION_RECONSTRUIDA.rds","CSV/03_HJ_elipses_misma_muestra.csv")),
 "COMPLEMENTARES_2026-10-30/03_Capital_atencao/entradas_congeladas.rds",
 "COMPLEMENTARES_2026-10-30/03_Capital_atencao/resultados/G3/MITAD_REUTILIZADA.rds")
hash <- tools::md5sum(fuentes)
p <- readRDS(fuentes[1]);h <- readRDS(fuentes[2]);eb <- fread(fuentes[3]);f <- readRDS(fuentes[4]);g3conf <- readRDS(fuentes[5])
ragg::agg_png(file.path(out,"QA/dispositivo_auxiliar.png"),width=1200,height=1000,res=100)
pal <- c(Bajo="#0072B2",Intermedio="#009E73",Alto="#D55E00",Ruido="#999999")
riesgo_G3 <- c(`1`="Intermedio",`2`="Bajo",`3`="Alto",`0`="Ruido")
mapa <- as.data.table(p$mayoria)
mapa[,perfil:=paste0("perfil_",perfil_G9)]
mapa[,riesgo:=unname(riesgo_G3[sub("perfil_","",destino_G3)])]
stopifnot(identical(mapa$riesgo,c("Alto","Intermedio","Alto","Bajo","Intermedio","Intermedio","Intermedio","Intermedio","Bajo")))
fwrite(mapa,file.path(out,"CORRESPONDENCIA_RIESGO_G9_G3.csv"))
grupo <- function(perfil) factor(mapa$riesgo[match(as.character(perfil),mapa$perfil)],levels=c("Bajo","Intermedio","Alto"))
dec <- scales::label_number(decimal.mark=",",big.mark=".")
pct <- scales::label_percent(decimal.mark=",",big.mark=".",accuracy=1)
pt_mm <- 10.5/ggplot2::.pt
tema <- theme_minimal(base_size=10.5,base_family="Arial")+
 theme(text=element_text(size=10.5,colour="#252525"),
  axis.text=element_text(size=10,colour="#333333"),axis.title=element_text(size=10.5),
  strip.text=element_text(size=10.5,face="bold"),strip.background=element_rect(fill="#F5F6F7",colour=NA),
  legend.text=element_text(size=10),legend.title=element_text(size=10),
  legend.position="bottom",legend.key.width=unit(.65,"cm"),legend.key.height=unit(.45,"cm"),
  legend.margin=margin(0,0,0,0),legend.box.margin=margin(0,0,0,0),
  panel.grid.major=element_line(colour="#E4E7E9",linewidth=.25),panel.grid.minor=element_blank(),
  panel.spacing=unit(.35,"cm"),plot.margin=margin(8,9,8,8),
  plot.title=element_blank(),plot.subtitle=element_blank(),plot.caption=element_blank())
guardar <- function(g,nombre,alto) {
 seleccion <- commandArgs(trailingOnly=TRUE)
 if(length(seleccion) && !nombre %in% seleccion) return(invisible(NULL))
 ggsave(file.path(out,"PDF",paste0(nombre,".pdf")),g,width=16,height=alto,units="cm",
  device=grDevices::cairo_pdf,family="Arial",bg="white",limitsize=FALSE)
 ggsave(file.path(out,"PNG",paste0(nombre,".png")),g,width=16,height=alto,units="cm",
  device=ragg::agg_png,dpi=300,bg="white",limitsize=FALSE)
 cat("Figura terminada: ",nombre," (16 x ",alto," cm)\n",sep="")
}

# 1. Diagonal: mejor familia por el mayor BIC guardado en G=1..10.
b <- copy(p$bic)
diag <- b[modelo %in% c("EEI","VEI","EVI","VVI"),.(mejor_BIC=max(BIC)),by=modelo][order(-mejor_BIC)]$modelo[1]
stopifnot(diag=="VVI")
b[,destacado:=ifelse(modelo=="VVV","VVV",ifelse(modelo==diag,paste0(diag," (diagonal)"),"Otros modelos"))]
g <- ggplot()+
 geom_line(data=b[!modelo %in% c("VVV",diag)],aes(G,BIC,group=modelo),colour="#D2D6D9",linewidth=.45)+
 geom_line(data=b[modelo %in% c("VVV",diag)],aes(G,BIC,colour=destacado,linetype=destacado,group=modelo),linewidth=.9)+
 geom_point(data=b[modelo %in% c("VVV",diag)],aes(G,BIC,colour=destacado,shape=destacado),size=1.8)+
 scale_colour_manual(values=c(VVV="#252525","VVI (diagonal)"="#9A559B"),name=NULL)+
 scale_linetype_manual(values=c(VVV="solid","VVI (diagonal)"="longdash"),name=NULL)+
 scale_shape_manual(values=c(VVV=16,"VVI (diagonal)"=17),name=NULL)+
 scale_x_continuous(breaks=1:10)+scale_y_continuous(labels=dec,breaks=scales::breaks_pretty(n=5))+
 labs(x="Número de perfiles (G)",y="BIC")+tema
guardar(g,"01_BIC",10.5)

# 2. Nueve perfiles, ordenados por grupo y centroide de volatilidad; IC intactos.
tc <- copy(p$centroides)
orden <- unlist(lapply(c("Bajo","Intermedio","Alto"),function(gr) {
 perfiles <- mapa[riesgo==gr,perfil];perfiles[order(p$cent_z[perfiles,"V_3y"])]
}),use.names=FALSE)
tc[,riesgo:=grupo(perfil)];tc[,indice:=match(perfil,orden)]
labels_ind <- c(P_3y="Rendimiento",V_3y="Volatilidad",Drawdown="Pérdida máxima",BetaSP="Beta")
tc[,indicador:=factor(indicador,levels=names(labels_ind),labels=labels_ind)]
bandas <- data.table(xmin=c(.5,2.5,7.5),xmax=c(2.5,7.5,9.5),riesgo=factor(c("Bajo","Intermedio","Alto"),levels=c("Bajo","Intermedio","Alto")))
g <- ggplot(tc,aes(indice,media_z,colour=riesgo))+
 geom_rect(data=bandas,aes(xmin=xmin,xmax=xmax,ymin=-Inf,ymax=Inf,fill=riesgo),inherit.aes=FALSE,alpha=.045,show.legend=FALSE)+
 geom_hline(yintercept=0,colour="#91999F",linetype="dashed",linewidth=.3)+
 geom_vline(xintercept=c(2.5,7.5),colour="#C5CBD0",linewidth=.3)+
 geom_errorbar(aes(ymin=ic_inf,ymax=ic_sup),width=.18,linewidth=.55)+geom_point(size=2.1)+
 facet_wrap(~indicador,ncol=1,scales="free_y")+
 scale_colour_manual(values=pal,name="Riesgo",drop=FALSE)+scale_fill_manual(values=pal,guide="none")+
 scale_x_continuous(breaks=1:9,labels=sub("perfil_","",orden),limits=c(.5,9.5),expand=expansion(mult=0))+
 scale_y_continuous(labels=dec,breaks=scales::breaks_pretty(n=4))+
 labs(x="Perfil",y="Centroide (z)")+tema
guardar(g,"02_Perfiles_IC",19)

# 3. Las mismas elipses y SVD, sin recalcular la descomposicion ni el factor de flechas.
eb[,riesgo:=grupo(perfil)]
cc <- copy(h$centros);cc[,riesgo:=grupo(perfil)]
cc[,`:=`(x_lab=d1+c(.20,.20,.55,-.30,-.45,-.55,.35,.85,-.25),
 y_lab=d2+c(-.65,.75,-.40,-.60,-.70,.45,.20,.45,.30))]
fl <- copy(h$flechas)
fl[,`:=`(x_lab=d1+c(-.2,-.35,.15,.05),y_lab=d2+c(.60,-.65,.65,.60))]
limx <- range(c(eb$x,fl$x_lab,cc$x_lab))+c(-1.6,1.7)
limy <- range(c(eb$y,fl$y_lab,cc$y_lab))+c(-.9,1)
g <- ggplot()+geom_hline(yintercept=0,colour="#ABB2B8",linewidth=.3)+geom_vline(xintercept=0,colour="#ABB2B8",linewidth=.3)+
 geom_path(data=eb,aes(x,y,group=perfil,colour=riesgo),linewidth=.5,alpha=.7,show.legend=FALSE)+
 geom_segment(data=fl,aes(x=0,y=0,xend=d1,yend=d2),colour="#8A8A8A",linewidth=.3,arrow=arrow(length=unit(.15,"cm"),type="closed"))+
 geom_text(data=fl,aes(x_lab,y_lab,label=etiqueta),colour="#555555",size=pt_mm,family="Arial")+
 geom_segment(data=cc,aes(d1,d2,xend=x_lab,yend=y_lab,colour=riesgo),linewidth=.3,show.legend=FALSE)+
 geom_point(data=cc,aes(d1,d2,colour=riesgo),size=2.4)+
 geom_label(data=cc,aes(x_lab,y_lab,label=numero,colour=riesgo),fill="white",size=11/ggplot2::.pt,
  linewidth=.2,label.padding=unit(.12,"lines"),fontface="bold",show.legend=FALSE)+
 scale_colour_manual(values=pal,name="Riesgo",drop=FALSE)+
 scale_x_continuous(labels=dec,breaks=scales::breaks_pretty(n=5))+
 scale_y_continuous(labels=dec,breaks=scales::breaks_pretty(n=5))+
 coord_equal(xlim=limx,ylim=limy,clip="off")+
 labs(x="Dimensión 1 (63,6 %)",y="Dimensión 2 (23,7 %)")+tema
guardar(g,"03_HJ_Elipses_Centroides",14)

# 4. Principal + siete especificaciones + adicional sin Drawdown.
mu <- copy(p$multiverso)
mu[,etiqueta:=paste0(ifelse(indicadores=="4","4 indicadores","5 indicadores")," · ",ifelse(ruido,"con ruido","sin ruido"),
 "\n",ifelse(unidad=="todas","Todas las carteras","Una cartera por gestor"))]
mu[principal==TRUE,etiqueta:="Principal · 4 indicadores\nCon ruido · todas las carteras"]
mu[,adicional:=FALSE]
mu <- rbindlist(list(mu,data.table(G=p$sin_Drawdown$G,ARI=p$sin_Drawdown$ARI,principal=FALSE,adicional=TRUE,
 etiqueta="Sin pérdida máxima\nAdicional (fuera de 4/7)")),fill=TRUE)
mu[,fila:=rev(seq_len(.N))]
g <- ggplot(mu,aes(ARI,fila))+
 geom_vline(xintercept=.65,colour="#747D85",linetype="dashed",linewidth=.5)+
 geom_vline(xintercept=1.11,colour="#D6DADF",linewidth=.3)+
 geom_point(aes(shape=ifelse(principal,"Principal",ifelse(adicional,"Adicional","Alternativa"))),size=2.5,colour="#3F4850",show.legend=FALSE)+
 geom_label(aes(x=ifelse(ARI>.9,ARI-.04,ARI+.035),label=gsub(".",",",sprintf("%.3f",ARI),fixed=TRUE),hjust=ifelse(ARI>.9,1,0)),
  size=pt_mm,fill="white",linewidth=0,label.padding=unit(.035,"lines"),label.r=unit(0,"lines"))+
 geom_text(aes(x=1.23,label=G),size=pt_mm)+
 annotate("text",x=1.23,y=9.77,label="G",fontface="bold",size=pt_mm)+
 scale_shape_manual(values=c(Principal=18,Adicional=17,Alternativa=16))+
 scale_y_continuous(breaks=mu$fila,labels=mu$etiqueta,limits=c(.35,10),expand=expansion(mult=0))+
 scale_x_continuous(breaks=c(0,.2,.4,.65,.8,1),labels=scales::label_number(accuracy=.01,decimal.mark=","),limits=c(0,1.32),expand=expansion(mult=0))+
 labs(x="ARI frente a la solución principal",y=NULL)+tema+theme(panel.grid.major.y=element_blank())
guardar(g,"04_Multiverso",14)

# 5. Dos respuestas x dos mitades. Ventana visual central, sin filtrar el ajuste.
datos <- list();rectas <- list();cortes <- list();ventanas <- list()
lineas <- rbindlist(p$lineas)
orden_panel <- c("Exploración · publicado","Confirmación · publicado","Exploración · + σ²/2","Confirmación · + σ²/2")
for(nom in names(p$riskdat)) {
 rr <- p$riskdat[[nom]];dat <- copy(rr$datos)
 cl <- if(rr$mitad=="exploracion") f$modelos[["3"]]$classification else g3conf$clasificacion
 stopifnot(nrow(dat)==length(cl))
  original <- if(rr$mitad=="exploracion") f$division$expl else f$division$conf
  stopifnot(identical(dat$V_3y,original$V_3y))
 etiqueta <- paste0(if(rr$mitad=="exploracion")"Exploración" else "Confirmación"," · ",if(rr$ajustado)"+ σ²/2" else "publicado")
 dat[,`:=`(riesgo=factor(unname(riesgo_G3[as.character(cl)]),levels=names(pal)),panel=etiqueta)]
 # Mantener limites iguales entre mitades para cada respuesta.
 pares <- Filter(function(x)x$ajustado==rr$ajustado,p$riskdat)
 vx <- unlist(lapply(pares,function(x)x$datos$V_3y));vy<-unlist(lapply(pares,function(x)x$datos$yy))
 xlim <- c(0,as.numeric(quantile(vx,.995)))
 ylim <- as.numeric(quantile(vy,c(.005,.995)))
 dat[,visible:=V_3y>=xlim[1]&V_3y<=xlim[2]&yy>=ylim[1]&yy<=ylim[2]]
 ventanas[[nom]] <- data.table(analisis=nom,n=nrow(dat),n_fuera_ventana=sum(!dat$visible),xmin=xlim[1],xmax=xlim[2],ymin=ylim[1],ymax=ylim[2])
 datos[[nom]] <- dat
 ln <- lineas[analisis==nom];ln[,panel:=etiqueta]
 rectas[[nom]] <- ln
 cortes[[nom]] <- data.table(panel=etiqueta,corte=rr$corte)
}
dd <- rbindlist(datos);ll<-rbindlist(rectas);ct<-rbindlist(cortes)
for(tab in list(dd,ll,ct)) tab[,panel:=factor(panel,levels=orden_panel)]
vt <- rbindlist(ventanas)
anclas <- rbindlist(lapply(seq_len(nrow(vt)),function(i) {
 rr<-p$riskdat[[vt$analisis[i]]]
 lab<-paste0(if(rr$mitad=="exploracion")"Exploración" else "Confirmación"," · ",if(rr$ajustado)"+ σ²/2" else "publicado")
 data.table(panel=factor(lab,levels=orden_panel),V_graf=c(vt$xmin[i],vt$xmax[i]),y_graf=c(vt$ymin[i],vt$ymax[i]))
}))
# No se recalculan coeficientes: recorte visual por panel conservando puntos completos en dd.
dd[,`:=`(V_graf=V_3y,y_graf=yy)]
ll[,`:=`(V_graf=V_3y,y_graf=ajuste)]
# Facilita escalas por respuesta con el mismo rango en ambas mitades.
for(i in seq_len(nrow(vt))) {
 nm <- vt$analisis[i]; rr <- p$riskdat[[nm]]
 lab <- paste0(if(rr$mitad=="exploracion")"Exploración" else "Confirmación"," · ",if(rr$ajustado)"+ σ²/2" else "publicado")
 # Se omiten de la capa grafica los puntos fuera de ventana, nunca de los datos o ajustes.
 dd[as.character(panel)==lab & !visible,`:=`(V_graf=NA_real_,y_graf=NA_real_)]
 ll[as.character(panel)==lab & (V_3y<vt$xmin[i]|V_3y>vt$xmax[i]|ajuste<vt$ymin[i]|ajuste>vt$ymax[i]),`:=`(V_graf=NA_real_,y_graf=NA_real_)]
}
g <- ggplot(dd,aes(V_graf,y_graf))+
 geom_blank(data=anclas)+
 geom_point(aes(colour=riesgo),alpha=.10,size=.45,na.rm=TRUE)+
 geom_line(data=ll,aes(V_graf,y_graf,group=segmento,linetype=segmento),colour="#252525",linewidth=.75,na.rm=TRUE)+
 geom_vline(data=ct,aes(xintercept=corte),colour="#69727A",linetype="dotdash",linewidth=.4)+
 facet_wrap(~panel,ncol=2,scales="free_y")+
 scale_colour_manual(values=pal,name="Riesgo",drop=FALSE)+
 scale_linetype_manual(values=c("Inferior al corte"="solid","Igual o superior al corte"="longdash"),
  breaks=c("Inferior al corte","Igual o superior al corte"),
  labels=c("Inferior al corte","Superior al corte"),name="Tramo")+
 scale_x_continuous(labels=pct,breaks=scales::breaks_pretty(n=3),expand=expansion(mult=c(.01,.025)))+
 scale_y_continuous(labels=pct,breaks=scales::breaks_pretty(n=4),expand=expansion(mult=c(.03,.03)))+
 guides(colour=guide_legend(order=1,nrow=1,override.aes=list(alpha=1,size=2)),linetype=guide_legend(order=2,nrow=1))+
 labs(x="Volatilidad anualizada (3 años)",y="Rendimiento anualizado / rendimiento + σ²/2")+tema+
 theme(legend.box="vertical",panel.spacing=unit(.55,"cm"))
guardar(g,"05_Dos_Rectas",18)
fwrite(vt,file.path(out,"VENTANAS_DOS_RECTAS.csv"))

stopifnot(identical(hash,tools::md5sum(fuentes)))
saveRDS(list(fuentes_md5=hash,anchura_cm=16,fuente_minima_pt=10,mejor_diagonal=diag,
 mapa_riesgo=mapa,orden_perfiles=orden,ventanas=vt,modelos_reestimados=FALSE),file.path(out,"VERIFICACION_DATOS.rds"))
dev.off()
cat("CINCO FIGURAS LISTAS; fuentes intactas; ningun modelo reestimado.\n")
