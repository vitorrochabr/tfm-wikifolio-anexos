# Solo presentacion de los coeficientes y datos ya guardados.
Sys.setlocale("LC_CTYPE","English_United States.utf8")
source("00_configuracion.R",encoding="UTF-8")
suppressPackageStartupMessages({library(data.table);library(ggplot2);library(grid)})
out <- "../../figuras/fuentes/figuras_06_risco_revisadas_2026-11-02"
prev <- "../../figuras/fuentes/pacote_redacao_cap3_cap4_2026-10-31"
dir.create(file.path(out,"PDF"),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,"PNG"),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,"QA"),recursive=TRUE,showWarnings=FALSE)
fuentes <- c(file.path(prev,"EXTRACCION_COMPLETA.rds"),
 "COMPLEMENTARES_2026-10-30/03_Capital_atencao/entradas_congeladas.rds",
 "COMPLEMENTARES_2026-10-30/03_Capital_atencao/resultados/G3/MITAD_REUTILIZADA.rds",
 "../../figuras/fuentes/figuras_cap4_16cm_2026-11-02/PDF/03_HJ_Elipses_Centroides.pdf",
 "../../figuras/fuentes/figuras_cap4_16cm_2026-11-02/PNG/03_HJ_Elipses_Centroides.png")
hash <- tools::md5sum(fuentes)
p <- readRDS(fuentes[1]);f <- readRDS(fuentes[2]);conf <- readRDS(fuentes[3])
pal <- c(Bajo="#0072B2",Intermedio="#009E73",Alto="#D55E00",Ruido="#999999")
grupos <- c(`0`="Ruido",`1`="Intermedio",`2`="Bajo",`3`="Alto")
ragg::agg_png(file.path(out,"QA/dispositivo.png"),width=1000,height=1000,res=100)
tema <- theme_minimal(base_size=12,base_family="Arial")+
 theme(text=element_text(size=12,colour="#252525"),axis.text=element_text(size=11.5,colour="#333333"),
  axis.title=element_text(size=12),strip.text=element_text(size=12.5,face="bold"),
  strip.background=element_rect(fill="#F4F5F6",colour=NA),
  panel.grid.major=element_line(colour="#E3E6E8",linewidth=.3),panel.grid.minor=element_blank(),
  panel.spacing=unit(.65,"cm"),legend.position="bottom",legend.box="vertical",
  legend.text=element_text(size=11),legend.title=element_text(size=11),
  legend.key.width=unit(.75,"cm"),legend.key.height=unit(.5,"cm"),
  legend.margin=margin(0,0,0,0),plot.margin=margin(10,12,9,10),
  plot.title=element_blank(),plot.subtitle=element_blank(),plot.caption=element_blank())
limx <- c(0,1.1);limy <- c(-.4,1)
datos <- list();lineas <- list();cortes <- list();registro <- list()
ln <- rbindlist(p$lineas)
for(nom in names(p$riskdat)) {
 r <- p$riskdat[[nom]];d <- copy(r$datos)
 original <- if(r$mitad=="exploracion") f$division$expl else f$division$conf
 cl <- if(r$mitad=="exploracion") f$modelos[["3"]]$classification else conf$clasificacion
 stopifnot(identical(d$V_3y,original$V_3y),length(cl)==nrow(d))
 d[,`:=`(mitad=factor(if(r$mitad=="exploracion")"Exploración" else "Confirmación",levels=c("Exploración","Confirmación")),
  respuesta=if(r$ajustado)"ajustado" else "publicado",riesgo=factor(unname(grupos[as.character(cl)]),levels=names(pal)))]
 datos[[nom]] <- d
 a <- ln[analisis==nom];a[,`:=`(mitad=d$mitad[1],respuesta=d$respuesta[1])];lineas[[nom]]<-a
 cortes[[nom]]<-data.table(mitad=d$mitad[1],respuesta=d$respuesta[1],corte=r$corte,
  etiqueta=paste0("Corte: ",formatC(100*r$corte,format="f",digits=2,decimal.mark=",")," %"))
 registro[[nom]]<-data.table(analisis=nom,n=nrow(d),fuera_ventana=sum(d$V_3y<limx[1]|d$V_3y>limx[2]|d$yy<limy[1]|d$yy>limy[2]),
  xmin=limx[1],xmax=limx[2],ymin=limy[1],ymax=limy[2])
}
dd <- rbindlist(datos);ll <- rbindlist(lineas);ct <- rbindlist(cortes)
graficar <- function(respuesta_elegida,mitad_elegida=NULL) {
 d <- dd[respuesta==respuesta_elegida];l <- ll[respuesta==respuesta_elegida];c <- ct[respuesta==respuesta_elegida]
 if(!is.null(mitad_elegida)) {d<-d[as.character(mitad)==mitad_elegida];l<-l[as.character(mitad)==mitad_elegida];c<-c[as.character(mitad)==mitad_elegida]}
 g <- ggplot(d,aes(V_3y,yy))+
  geom_hline(yintercept=0,colour="#ABB1B7",linewidth=.35)+
  geom_point(aes(colour=riesgo),alpha=.16,size=.55,stroke=0)+
  geom_vline(data=c,aes(xintercept=corte),colour="#68727B",linetype="dotdash",linewidth=.45)+
  geom_line(data=l,aes(V_3y,ajuste,group=segmento,linetype=segmento),colour="#202020",linewidth=.95)+
  geom_label(data=c,aes(x=corte+.035,y=.94,label=etiqueta),inherit.aes=FALSE,hjust=0,
   size=11.5/ggplot2::.pt,fill="white",colour="#47515A",linewidth=0,label.padding=unit(.1,"lines"))+
  facet_wrap(~mitad,ncol=1,scales="fixed")+
  scale_colour_manual(values=pal,name="Riesgo",drop=FALSE)+
  scale_linetype_manual(values=c("Inferior al corte"="solid","Igual o superior al corte"="longdash"),
   breaks=c("Inferior al corte","Igual o superior al corte"),labels=c("Inferior al corte","Superior al corte"),name="Tramo")+
  scale_x_continuous(breaks=seq(0,1,.2),labels=scales::label_percent(accuracy=1,decimal.mark=","),expand=expansion(mult=0))+
  scale_y_continuous(breaks=seq(-.4,1,.2),labels=scales::label_percent(accuracy=1,decimal.mark=","),expand=expansion(mult=0))+
  coord_cartesian(xlim=limx,ylim=limy,expand=FALSE)+
  guides(colour=guide_legend(order=1,nrow=1,override.aes=list(alpha=1,size=2.5)),linetype=guide_legend(order=2,nrow=1))+
  labs(x="Volatilidad anualizada (3 años)",y=if(respuesta_elegida=="publicado")"Rendimiento anualizado (3 años)" else "Rendimiento anualizado + σ²/2")+tema
 g
}
guardar <- function(g,nombre,alto) {
 ggsave(file.path(out,"PDF",paste0(nombre,".pdf")),g,width=16,height=alto,units="cm",device=grDevices::cairo_pdf,family="Arial",bg="white")
 ggsave(file.path(out,"PNG",paste0(nombre,".png")),g,width=16,height=alto,units="cm",device=ragg::agg_png,dpi=300,bg="white")
 cat("Guardado: ",nombre,"\n",sep="")
}
guardar(graficar("publicado"),"06_Publicado_ambas_mitades",19)
guardar(graficar("ajustado"),"06_Sensibilidad_ambas_mitades",19)
for(resp in c("publicado","ajustado")) for(mt in c("Exploración","Confirmación")) {
 slug<-paste0("06_Riesgo_",if(mt=="Exploración")"exploracion" else "confirmacion","_",if(resp=="publicado")"P_3y" else "ajustado")
 guardar(graficar(resp,mt),slug,11.5)
}
fwrite(rbindlist(registro),file.path(out,"VENTANA_COMUN_Y_RECUENTOS.csv"))
stopifnot(identical(hash,tools::md5sum(fuentes)))
saveRDS(list(fuentes_md5=hash,anchura_cm=16,alpha_puntos=.16,limites_x=limx,limites_y=limy,
 ejes_identicos_en_todos=TRUE,HJ_sin_cambios=TRUE,modelos_reestimados=FALSE),file.path(out,"VERIFICACION_DATOS.rds"))
dev.off()
cat("SEIS FIGURAS REVISADAS; ejes iguales; HJ intacto; ningun ajuste nuevo.\n")
