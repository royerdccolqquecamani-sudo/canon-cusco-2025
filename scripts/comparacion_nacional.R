# COMPLEMENTO FASE 2 - Cusco versus Peru y resto del Peru.
# Misma fuente y criterio de inversion de la fase 1: proyectos,
# gobiernos locales y montos PIM/devengado anual. No sumar PIM mensuales.
pk <- c("data.table","ggplot2","scales")
faltan <- pk[!vapply(pk,requireNamespace,logical(1),quietly=TRUE)]
if(length(faltan)) install.packages(faltan,repos="https://cloud.r-project.org")
invisible(lapply(c("data.table","ggplot2"),library,character.only=TRUE))
raw <- "data_raw/2025-Gasto-Devengado-Mensual.csv"
if(!file.exists(raw)) stop("Falta el CSV original MEF en data_raw/.")
dir.create("outputs/tablas",recursive=TRUE,showWarnings=FALSE)
dir.create("outputs/figuras",recursive=TRUE,showWarnings=FALSE)

cols <- c("NIVEL_GOBIERNO_NOMBRE","DEPARTAMENTO_EJECUTORA",
          "PROVINCIA_EJECUTORA","DISTRITO_EJECUTORA","TIPO_ACT_PROY",
          "MONTO_PIM","MONTO_DEVENGADO_ANUAL")
hdr <- names(fread(raw,nrows=0L))
stopifnot(all(cols %in% hdr))
message("Leyendo solo siete columnas del MEF (puede tomar unos minutos)...")
gasto <- fread(raw,select=cols,encoding="UTF-8",
              colClasses=list(character=cols[1:5]),showProgress=TRUE)
stopifnot(nrow(gasto)==2807176L)
setnames(gasto,cols,c("nivel","dep","prov","dist","tipo","pim","dev"))
gasto <- gasto[nivel=="GOBIERNOS LOCALES" & grepl("PROYECTO",tipo)]
stopifnot(all(is.finite(gasto$pim)),all(is.finite(gasto$dev)))
# UBIGEO de la ejecutora, conservando ceros iniciales.
pad <- function(x) sprintf("%02d",suppressWarnings(as.integer(x)))
gasto[, `:=`(dep=pad(dep),prov=pad(prov),dist=pad(dist))]
gasto[,ubigeo:=paste0(dep,prov,dist)]
stopifnot(all(grepl("^[0-9]{6}$",gasto$ubigeo)), all(gasto$prov!="00"), all(gasto$dist!="00"))
municipal <- gasto[,.(pim=sum(pim),dev=sum(dev)),by=ubigeo]
municipal[, `:=`(pim = as.numeric(pim), dev = as.numeric(dev))]
# Prueba de identidad de los totales agregados de Cusco
# contra la base limpia existente: hace comparable el indicador.
panel <- fread("data_clean/panel_municipal_cusco_2025.csv",colClasses=list(character="ubigeo"))
cusco <- municipal[startsWith(ubigeo,"08")]
stopifnot(nrow(panel)==116L, nrow(cusco)==116L, setequal(cusco$ubigeo,panel$ubigeo))
j <- match(cusco$ubigeo,panel$ubigeo)
stopifnot(max(abs(cusco$pim-panel$pim_inv[j]))<0.1,
          max(abs(cusco$dev-panel$dev_inv[j]))<0.1)

sintesis <- function(d,nom) {
  d <- copy(d)
  d[, tasa := fifelse(pim > 0, dev/pim, NA_real_)]
  data.table(
    ambito = nom,
    n_municipalidades = nrow(d),
    n_con_pim_positivo = sum(d$pim > 0),
    pim_soles = sum(d$pim),
    devengado_soles = sum(d$dev),
    ejecucion_global = sum(d$dev)/sum(d$pim),
    promedio_municipal = mean(d$tasa, na.rm = TRUE)
  )
}
res <- rbindlist(list(sintesis(cusco,"Cusco"),sintesis(municipal,"Peru"),
                     sintesis(municipal[!startsWith(ubigeo,"08")],"Resto del Peru")))
ref <- res[ambito=="Peru",ejecucion_global]
res[, diferencia_pp_vs_peru:=100*(ejecucion_global-ref)]
fwrite(res,"outputs/tablas/08_comparacion_cusco_nacional.csv")
print(res[,.(ambito,n_municipalidades,n_con_pim_positivo,
    ejecucion_global_pct=round(100*ejecucion_global,2),
    promedio_municipal_pct=round(100*promedio_municipal,2),
    diferencia_pp_vs_peru=round(diferencia_pp_vs_peru,2))])
res[,ambito:=factor(ambito,levels=c("Resto del Peru","Peru","Cusco"))]
g <- ggplot(res,aes(x=ejecucion_global,y=ambito,fill=ambito))+
  geom_col(width=0.58)+
  geom_vline(xintercept=ref,linetype="dashed",color="#6B7280",linewidth=0.5)+
  geom_text(aes(label=scales::percent(ejecucion_global,accuracy=0.01)),
            hjust=-0.18,size=5,color="#16324F",fontface="bold")+
  scale_fill_manual(values=c("Cusco"="#2B6F8E","Peru"="#45566D","Resto del Peru"="#A0B0BA"),
                    guide="none")+
  scale_x_continuous(labels=scales::label_percent(accuracy=1),
      limits=c(0,max(1.08,max(res$ejecucion_global)+0.12)),expand=c(0,0))+
  labs(title="Ejecucion de la inversion: Cusco frente al Peru",
       subtitle="Gobiernos locales, proyectos de inversion | 2025",
       x="Devengado / PIM",y=NULL,
       caption="Fuente: MEF, datos abiertos de gasto 2025. Peru incluye Cusco. Elaboracion propia.")+
  theme_minimal(base_size=13)+
  theme(panel.grid.major.y=element_blank(),panel.grid.minor=element_blank(),
        axis.text.y=element_text(face="bold",color="#294354"),
        plot.title=element_text(face="bold",color="#162E46",size=19),
        plot.subtitle=element_text(color="#526477",margin=margin(b=15)),
        plot.caption=element_text(hjust=0,color="#596C7A"),
        plot.margin=margin(18,22,18,18))
ggsave("outputs/figuras/fig6_comparacion_cusco_nacional.png",g,width=10,height=5.5,dpi=300,bg="white")
cat("\n[LISTO] Comparacion nacional validada contra los 116 municipios de Cusco.\n")
