# CORRECCION RAPIDA DE POBLACION (FASE 1).
# Ejecutar desde la raiz del proyecto. NO vuelve a descargar ni leer los CSV
# gigantes del MEF. Actualiza las bases existentes conservando los montos.
# Luego ejecutar scripts/fase2_canon_ejecucion.R para regenerar resultados.

if (!file.exists("Canon_Cusco_Limpio.Rproj") ||
    !file.exists("data_clean/base_cusco_2025.rds"))
  stop("Abre Canon_Cusco_Limpio.Rproj y ejecuta el script desde la raiz del proyecto.")

pks <- c("data.table", "readxl", "stringi", "writexl")
faltan <- pks[!vapply(pks, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan)) install.packages(faltan)
suppressPackageStartupMessages(library(data.table))

source("scripts/leer_poblacion_inei_2025.R", encoding = "UTF-8")
pob <- cargar_poblacion(anio = 2025L)
fuente <- attr(pob, "fuente")
base <- readRDS("data_clean/base_cusco_2025.rds")
stopifnot(all(c("panel","canon","financ","region") %in% names(base)))
panel <- copy(as.data.table(base$panel))
canon <- copy(as.data.table(base$canon))
financ <- copy(as.data.table(base$financ))
region <- copy(as.data.table(base$region))

stopifnot(nrow(panel) == 116, !anyDuplicated(panel$ubigeo),
          setequal(as.character(panel$ubigeo), pob$ubigeo))
old <- copy(panel)
auditoria <- data.table(ubigeo = as.character(panel$ubigeo),
                        distrito = as.character(panel$distrito_inei),
                        poblacion_anterior = panel$poblacion)
auditoria[, poblacion_2025 := pob$poblacion[match(ubigeo, pob$ubigeo)]]
auditoria[, diferencia := poblacion_2025 - poblacion_anterior]

actualizar <- function(dt, locales) {
  i <- which(locales %in% TRUE)
  j <- match(as.character(dt$ubigeo[i]), pob$ubigeo)
  if (anyNA(j)) stop("UBIGEO local sin correspondencia en el INEI.")
  dt[i, `:=`(poblacion = pob$poblacion[j],
             provincia_inei = pob$provincia_inei[j],
             distrito_inei = pob$distrito_inei[j])]
  dt
}
panel <- actualizar(panel, rep(TRUE, nrow(panel)))
canon <- actualizar(canon, canon$nivel_gob == "Local")
financ <- actualizar(financ, financ$nivel_gob == "Local")

log_pos <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & x > 0
  out[ok] <- log(x[ok])
  out
}
atip <- function(x, k = 3) {
  if (all(is.na(x))) return(rep(FALSE, length(x)))
  q <- quantile(x, c(.25,.75), na.rm = TRUE); i <- diff(q)
  (x < q[1L] - k * i | x > q[2L] + k * i) %in% TRUE
}

panel[, `:=`(financ_pc = financ_total_recaudado / poblacion,
              canon_pc = canon_total / poblacion,
              canon_reg_pc = canon_mas_regalia / poblacion,
              rdr_pc = fin_recursos_directamente_recaudados / poblacion,
              pim_inv_pc = pim_inv / poblacion)]
panel[, `:=`(log_financ_pc = log_pos(financ_pc),
              log_canon_pc = log_pos(canon_pc),
              log1p_canon_pc = log1p(pmax(canon_pc,0)),
              log1p_canon_reg_pc = log1p(pmax(canon_reg_pc,0)),
              atip_financ_pc = atip(log1p(pmax(financ_pc,0))),
              atip_canon_pc = atip(log1p(pmax(canon_pc,0))),
              atip_pim_inv_pc = atip(log1p(pmax(pim_inv_pc,0))))]
canon[nivel_gob == "Local", canon_pc := canon_soles / poblacion]
canon[, log_canon_pc := log_pos(canon_pc)]
financ[nivel_gob == "Local", recaudado_pc := recaudado_soles / poblacion]
financ[, log_recaudado_pc := log_pos(recaudado_pc)]

# Verificar que no se alteraron los montos ni la variable dependiente.
invariantes <- c("canon_total","canon_mas_regalia","pim_inv","dev_inv",
                 "ejec_inv","autonomia_fiscal","ejec_corriente")
stopifnot(all(vapply(invariantes, function(v) identical(panel[[v]],old[[v]]), logical(1))),
          all(is.finite(panel$poblacion) & panel$poblacion > 0),
          sum(panel$poblacion) == 1406165,
          !anyDuplicated(panel$ubigeo))

# Guardar respaldo de las entregas originales antes de modificar los archivos.
respaldo <- file.path("respaldo_antes_correccion",format(Sys.time(),"%Y%m%d_%H%M%S"))
dir.create(respaldo, recursive = TRUE, showWarnings = FALSE)
resp <- c("data_clean","outputs","outputs FASE 2","docs","diccionario_variables.xlsx")
resp <- resp[file.exists(resp)]
ok <- file.copy(resp, respaldo, recursive = TRUE)
if (!all(ok)) stop("No se pudo respaldar todo. No se modificaron los archivos originales.")

# Actualizar bitacora, incluido el total anterior y el nuevo.
bit <- fread("data_clean/bitacora_fase1.csv", colClasses = "character")
bit <- bit[etapa != "poblacion"]
for (v in c("atip_financ_pc","atip_canon_pc","atip_pim_inv_pc")) {
  item_v <- paste0("n_",v)
  bit[etapa == "panel" & item == item_v, valor := as.character(sum(panel[[v]],na.rm=TRUE))]
}
nueva <- data.table(etapa = "poblacion",
  item = c("fuente","md5","anio","total_anterior","total_habitantes","n_distritos","nota"),
  valor = c(fuente,unname(tools::md5sum(fuente)),"2025",as.character(sum(old$poblacion)),
            as.character(sum(panel$poblacion)),as.character(nrow(panel)),
            "Correccion: seleccionar el encabezado 2025; no extraer numeros de texto."))
bit <- rbind(bit,nueva)

dic <- lapply(readxl::excel_sheets("diccionario_variables.xlsx"), function(h)
  as.data.frame(readxl::read_excel("diccionario_variables.xlsx",sheet=h)))
names(dic) <- readxl::excel_sheets("diccionario_variables.xlsx")
dic$bitacora <- as.data.frame(bit)

# Regenerar de manera consistente los formatos utilizados por la Fase 2.
fwrite(panel, "data_clean/panel_municipal_cusco_2025.csv")
fwrite(canon, "data_clean/canon_cusco_2025.csv")
fwrite(financ, "data_clean/financiamiento_cusco_2025.csv")
fwrite(region, "data_clean/region_cusco_2025.csv")
saveRDS(list(canon=canon,financ=financ,panel=panel,region=region),
        "data_clean/base_cusco_2025.rds")
writexl::write_xlsx(list(panel_municipal=panel,canon=canon,financiamiento=financ,region=region),
                    "data_clean/base_cusco_2025.xlsx")
writexl::write_xlsx(dic,"diccionario_variables.xlsx")
fwrite(bit,"data_clean/bitacora_fase1.csv")
fwrite(auditoria,"data_clean/auditoria_poblacion_2025.csv")
writeLines(capture.output(sessionInfo()),"data_clean/sessionInfo.txt")

cat("\nCORRECCION DE POBLACION COMPLETADA\n",
    "Poblacion anterior: ",sum(old$poblacion),"\n",
    "Poblacion 2025: ",sum(panel$poblacion),"\n",
    "Montos MEF y ejecucion presupuestal: sin cambios.\n",
    "Respaldo: ",respaldo,"\n",
    "Ahora ejecuta: source('scripts/fase2_canon_ejecucion.R')\n",sep="")
