# COMPLEMENTO FASE 2 - mapa provincial de ejecucion de inversion.
# Ejecutar desde Canon_Cusco_Limpio.Rproj, despues de corregir la poblacion.
# Geometria de INEI suministrada por geoperu (referencial).
# El indicador provincial es SUMA(devengado)/SUMA(PIM), no media simple.

pk <- c("data.table","ggplot2","scales","sf","geoperu","ggrepel","stringi")
faltan <- pk[!vapply(pk,requireNamespace,logical(1),quietly=TRUE)]
if(length(faltan)) install.packages(faltan, repos="https://cloud.r-project.org")
invisible(lapply(c("data.table","ggplot2"),library,character.only=TRUE))
if(!file.exists("data_clean/panel_municipal_cusco_2025.csv"))
  stop("Abre el proyecto Canon_Cusco_Limpio.Rproj primero.")
dir.create("data_raw/cartografia",recursive=TRUE,showWarnings=FALSE)
dir.create("outputs/tablas",recursive=TRUE,showWarnings=FALSE)
dir.create("outputs/figuras",recursive=TRUE,showWarnings=FALSE)

panel <- fread("data_clean/panel_municipal_cusco_2025.csv",
               colClasses=list(character="ubigeo"))
stopifnot(nrow(panel)==116L, !anyDuplicated(panel$ubigeo),
          sum(panel$poblacion)==1406165, all(startsWith(panel$ubigeo,"08")))
panel[, codigo_prov := substr(ubigeo,1,4)]
prov <- panel[, .(
  n_municipalidades=.N,
  poblacion=sum(poblacion),
  pim_soles=sum(pim_inv),
  devengado_soles=sum(dev_inv),
  canon_regalias_soles=sum(canon_mas_regalia),
  media_municipal=mean(ejec_inv)
), by=.(codigo_prov, provincia=provincia_inei)]
prov[, `:=`(tasa_ejecucion=devengado_soles/pim_soles,
              canon_reg_pc=canon_regalias_soles/poblacion)]
stopifnot(nrow(prov)==13L, all(prov$pim_soles>0), sum(prov$n_municipalidades)==116)

# Llave de enlace para cartografia de nombres; el codigo UBIGEO provincial
# se toma de la base de 116 distritos. Se comprueban 13 coincidencias unicas.
norm <- function(x){
  x <- toupper(stringi::stri_trans_general(trimws(x),"Latin-ASCII"))
  x <- gsub("[[:space:]]+"," ",x)
  x[x=="QUISPICANCHIS"] <- "QUISPICANCHI"
  x
}
prov[, key:=norm(provincia)]
shp <- "data_raw/cartografia/cusco_provincias.shp"
if(!file.exists(shp)){
  message("Descargando cartografia INEI via geoperu...")
  # Se parte de los poligonos de Cusco por distrito y se disuelven por
  # provincia, evitando confundir provincias homonimas de otros departamentos.
  geo <- geoperu::get_geo_peru(geography="CUSCO",level="dep",
                               simplified=FALSE,showProgress=TRUE)
  if(!"provincia" %in% names(geo))
    stop("El servicio no devolvio la columna provincia. Revisa names(geo).")
  geo <- sf::st_make_valid(sf::st_transform(geo,32719))
  geo$key <- norm(geo$provincia)
  if(!setequal(unique(geo$key),prov$key))
    stop("Los nombres de provincias cartograficas y economicas no coinciden: ",
         paste(setdiff(prov$key,geo$key),collapse=", "))
  pol <- lapply(prov$key,function(k) sf::st_union(sf::st_geometry(geo[geo$key==k,])))
  # st_union(sfc) devuelve sfc de longitud uno; ensamblar como un poligono por provincia.
  geoms <- sf::st_sfc(lapply(pol,function(g) g[[1L]]),crs=sf::st_crs(geo))
  limites <- sf::st_sf(ubigeo=prov$codigo_prov, provincia=prov$provincia,
                       geometry=geoms)
  limites <- sf::st_cast(sf::st_make_valid(limites),"MULTIPOLYGON")
  stopifnot(nrow(limites)==13L)
  sf::st_write(limites,shp,delete_layer=TRUE,quiet=TRUE)
  writeLines(c(
    "Cartografia de referencia: INEI, descargada mediante geoperu::get_geo_peru.",
    paste("Version del paquete:", as.character(utils::packageVersion("geoperu"))),
    paste("Fecha de descarga:", Sys.Date()),
    paste("Poligonos distritales descargados:", nrow(geo)),
    "Geometrias disueltas a 13 provincias; tasas de 2025 calculadas con los 116 distritos.",
    "Limites referenciales; la fecha de referencia de las geometrias depende de la fuente.",
    "https://search.r-project.org/CRAN/refmans/geoperu/html/get_geo_peru.html"
  ),"data_raw/cartografia/fuente_cartografica.txt")
}
limites <- sf::st_read(shp,quiet=TRUE)
limites <- sf::st_transform(limites,32719)
stopifnot(nrow(limites)==13L, !anyDuplicated(limites$ubigeo),
          setequal(as.character(limites$ubigeo),prov$codigo_prov))
j <- match(as.character(limites$ubigeo),prov$codigo_prov)
limites$tasa <- prov$tasa_ejecucion[j]
limites$etiqueta <- paste0(tools::toTitleCase(tolower(prov$provincia[j])),
                       "\n",formatC(100*limites$tasa,format="f",digits=1),"%")
pts <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(limites)))
eti <- data.frame(x=pts[,1],y=pts[,2],etiqueta=limites$etiqueta)
g <- ggplot()+
  geom_sf(data=limites,aes(fill=tasa),color="#FFFFFF",linewidth=0.65)+
  ggrepel::geom_label_repel(data=eti,aes(x=x,y=y,label=etiqueta),
          size=3.1,box.padding=0.40,point.padding=0.20,segment.color="#4B5563",
          label.size=0.15,fill="#FFFFFF",color="#1E293B",seed=2025,
          max.overlaps=Inf,min.segment.length=0)+
  scale_fill_gradientn(colours=c("#F7D6A0","#F2A65A","#A8C8D8","#315E86"),
    labels=scales::label_percent(accuracy=1),limits=c(0.60,1.00),
    name="Ejecucion\nDevengado / PIM",oob=scales::squish)+
  coord_sf(datum=NA,expand=TRUE,clip="off")+
  labs(title="Ejecucion de la inversion publica municipal",
       subtitle="Cusco | 13 provincias, 2025 | Agregado presupuestal por provincia",
       caption="Fuente: MEF, gasto 2025; limites referenciales INEI via geoperu. Elaboracion propia.")+
  theme_void(base_size=12)+
  theme(legend.position="right",plot.title=element_text(face="bold",size=19,color="#162E46"),
        plot.subtitle=element_text(size=11,color="#526477",margin=margin(b=18)),
        plot.caption=element_text(size=8.5,color="#596C7A",hjust=0,margin=margin(t=15)),
        plot.margin=margin(20,24,20,24))
ggsave("outputs/figuras/fig5_mapa_ejecucion_provincial.png",g,
       width=11,height=8.2,dpi=300,bg="white")
ggsave("outputs/figuras/fig5_mapa_ejecucion_provincial.pdf",g,
       width=11,height=8.2,bg="white")
setorder(prov,codigo_prov)
fwrite(prov[,key:=NULL],"outputs/tablas/07_ejecucion_provincial.csv")
print(prov[,.(codigo_prov,provincia,n_municipalidades,
               ejecucion_pct=round(tasa_ejecucion*100,2))])
cat("\n[LISTO] 13 provincias. Shapefile guardado en data_raw/cartografia/; mapa en outputs/figuras/.\n")
