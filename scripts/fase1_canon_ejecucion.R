# =====================================================================
# FASE 1 - Canon y ejecucion de la inversion publica municipal
#          Region Cusco, ano 2025
#
# Pregunta: Como influyeron las transferencias por canon en la ejecucion
# presupuestal de la inversion (Devengado/PIM) de las municipalidades de
# Cusco en 2025, y en que medida la capacidad de gestion condiciono el
# resultado?
#
# FUENTES
#   MEF - Datos Abiertos: Ingreso Recaudado 2025   (canon, financiamiento)
#   MEF - Datos Abiertos: Gasto 2025               (PIM y devengado)
#   INEI - Poblacion total proyectada por distrito (al 30 de junio)
#
# ESTRUCTURA DEL REPO
#   /data_raw  /data_clean  /scripts  diccionario_variables.xlsx
#
# USO: abrir RStudio, fijar el directorio de trabajo en la carpeta raiz
#   (la que contiene data_raw/), y ejecutar este script.
# NOTAS
#  - El archivo esta escrito solo en ASCII (sin tildes) para evitar
#    problemas de codificacion al abrirlo en Windows.
#  - La descarga usa curl con reanudacion automatica (-C -) para tolerar
#    los cortes del servidor del MEF en archivos de mas de 2 GB.
#  - En el paso 6 detecta automaticamente cualquier Excel (.xlsx/.xls) o
#    CSV de poblacion INEI guardado en data_raw/ (solo 2025 o 2018-2026).
# =====================================================================

suppressPackageStartupMessages({
  library(data.table); library(janitor); library(stringr)
  library(stringi);    library(writexl)
})
options(timeout = 3600)           # los archivos del MEF pesan cientos de MB
for (d in c("data_raw", "data_clean", "scripts")) dir.create(d, showWarnings = FALSE)

# ---------------------------------------------------------------------
# 1. CONFIGURACION
# ---------------------------------------------------------------------
ANIO <- 2025
BASE <- "https://fs.datosabiertos.mef.gob.pe/datastorefiles/"

# Ingresos: hasta 2021 "AAAA-Ingreso-Recaudado.csv"; desde 2022 "...-Diario.csv"
ARCH_ING <- if (ANIO <= 2021) sprintf("%d-Ingreso-Recaudado.csv", ANIO) else
  sprintf("%d-Ingreso-Recaudado-Diario.csv", ANIO)

# Gasto: se prueban estos nombres en orden. VERIFICA en el portal cual
# existe; si ninguno baja, descarga el archivo a mano y copialo a data_raw/
ARCH_GASTO_CAND <- c(sprintf("%d-Gasto-Devengado-Mensual.csv", ANIO),
                     sprintf("%d-Gasto-Devengado-Diario.csv",  ANIO),
                     sprintf("%d-Gasto.csv",                   ANIO))

# Poblacion INEI: acepta serie 2018-2026 o archivo solo de ANIO (ej. 2025)
ARCH_POB_CAND <- c(
  "data_raw/poblacion_distrital_cusco_2018_2026.csv",
  sprintf("data_raw/poblacion_distrital_cusco_%d.csv", ANIO)
)

ENC              <- "UTF-8"   # si la bitacora reporta valores no UTF-8, usa "Latin-1"
INV_DEF          <- "proy"    # definicion principal de inversion: "proy" o "g26"
#   proy = tipo actividad/proyecto = PROYECTO (codigo 2xxxxxx)
#   g26  = generica 2.6 Adquisicion de activos no financieros
ELIMINAR_DUP     <- FALSE     # TRUE = elimina filas crudas duplicadas (por defecto solo se reportan)
K_IQR            <- 3         # atipico extremo: fuera de Q1 - k*IQR, Q3 + k*IQR
COL_MONTO_MANUAL <- "monto_recaudado_anual" # acumulado anual (evita tomar monto_recaudado_enero)

# ---------------------------------------------------------------------
# 2. FUNCIONES AUXILIARES Y BITACORA
# ---------------------------------------------------------------------
BIT <- data.table(etapa = character(), item = character(), valor = character())
reg <- function(etapa, item, valor) {
  BIT <<- rbind(BIT, data.table(etapa = etapa, item = item, valor = as.character(valor)))
  invisible(NULL)
}
num     <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))
limpiar <- function(x) toupper(stri_trans_general(x, "Latin-ASCII"))
pegar   <- function(dt, cols) do.call(paste, c(as.list(dt[, ..cols]), sep = " | "))

chequear_utf8 <- function(dt, etiqueta) {
  m <- unlist(lapply(head(dt, 2000), as.character), use.names = FALSE)
  m <- m[!is.na(m)]
  bad <- sum(!stri_enc_isutf8(m))
  reg(etiqueta, "valores_no_utf8_en_muestra", bad)
  if (bad > 0) warning(etiqueta, ": hay texto que no es UTF-8. Cambia ENC a 'Latin-1' y vuelve a correr.")
}

archivo_integro <- function(ruta, tam_esperado = NA_real_) {
  if (!file.exists(ruta) || file.size(ruta) < 1e5) return(FALSE)
  if (!is.na(tam_esperado) && tam_esperado > 0 && file.size(ruta) < tam_esperado) return(FALSE)
  hdr <- tryCatch(names(fread(ruta, nrows = 0, showProgress = FALSE)), error = function(e) NULL)
  if (is.null(hdr) || length(hdr) < 5) return(FALSE)
  con <- file(ruta, "rb")
  on.exit(close(con))
  n_bytes <- min(4096, file.size(ruta))
  seek(con, where = -n_bytes, origin = "end")
  raw_tail <- readBin(con, "raw", n = n_bytes)
  txt_tail <- rawToChar(raw_tail[raw_tail != as.raw(0)])
  lineas <- strsplit(txt_tail, "\r?\n", useBytes = TRUE)[[1]]
  lineas <- lineas[nzchar(gsub("[[:space:]]", "", lineas, useBytes = TRUE))]
  if (length(lineas) < 2) return(FALSE)
  ultima <- lineas[length(lineas)]
  n_cols_ult <- tryCatch(
    ncol(fread(text = paste0(ultima, "\n"), header = FALSE, showProgress = FALSE)),
    error = function(e) -1L
  )
  identical(as.integer(n_cols_ult), as.integer(length(hdr)))
}

obtener_tam_remoto <- function(url, curl_bin) {
  if (!nzchar(curl_bin)) return(NA_real_)
  hdrs <- tryCatch(
    suppressWarnings(system2(
      curl_bin,
      args = c("-sIL", "--http1.1", "-A", "Mozilla/5.0", "--connect-timeout", "20", url),
      stdout = TRUE, stderr = FALSE
    )),
    error = function(e) character()
  )
  if (length(hdrs) == 0) return(NA_real_)
  st <- grep("^HTTP/", hdrs, ignore.case = TRUE, value = TRUE)
  if (length(st) > 0 && !grepl("200|206", st[length(st)])) return(-1)
  cl <- grep("^content-length:", hdrs, ignore.case = TRUE, value = TRUE)
  if (length(cl) == 0) return(NA_real_)
  val <- suppressWarnings(as.numeric(trimws(sub("^content-length:", "", cl[length(cl)], ignore.case = TRUE))))
  if (is.na(val) || val <= 0) NA_real_ else val
}

es_html_error <- function(ruta) {
  if (!file.exists(ruta) || file.size(ruta) == 0) return(FALSE)
  con <- file(ruta, "rb")
  on.exit(close(con))
  ini <- rawToChar(readBin(con, "raw", n = min(200, file.size(ruta))))
  grepl("^\\s*<(!DOCTYPE|html|head|body)", ini, ignore.case = TRUE)
}

bajar <- function(archivos) {
  curl_bin <- Sys.which("curl")
  for (a in archivos) {
    destino <- file.path("data_raw", a)
    url <- paste0(BASE, a)
    
    # 1. Si ya existe y esta completo, no volver a bajar
    if (file.exists(destino) && !es_html_error(destino) && archivo_integro(destino)) {
      md5 <- unname(tools::md5sum(destino))
      message("MD5 ", a, ": ", md5)
      reg("descarga", paste0("archivo_", a), basename(destino))
      reg("descarga", paste0("md5_", a), md5)
      reg("descarga", paste0("fecha_", a), format(Sys.time(), "%Y-%m-%d %H:%M"))
      return(destino)
    }
    
    # 2. Verificar disponibilidad y tamano en el servidor del MEF
    tam_remoto <- obtener_tam_remoto(url, curl_bin)
    if (!is.na(tam_remoto) && tam_remoto < 0) {
      message("  Archivo no disponible en servidor MEF: ", a)
      next
    }
    if (file.exists(destino) && (es_html_error(destino) ||
                                 (!is.na(tam_remoto) && tam_remoto > 0 && file.size(destino) > tam_remoto))) {
      file.remove(destino)
    }
    
    if (!is.na(tam_remoto) && tam_remoto > 0) {
      message(sprintf("Descargando %s (%.1f MB) con reanudacion automatica ...", a, tam_remoto / 1048576))
    } else {
      message("Descargando ", a, " con reanudacion automatica ...")
    }
    
    # 3. Descarga con reanudacion (-C -) si el servidor corta la conexion
    if (nzchar(curl_bin)) {
      sin_avance <- 0L
      for (intento in 1:40) {
        sz_prev <- if (file.exists(destino)) file.size(destino) else 0
        args <- c(
          "-L", "--http1.1", "-A", "Mozilla/5.0",
          "--connect-timeout", "30",
          "--speed-limit", "10240", "--speed-time", "30",
          "-C", "-", "-o", destino, url
        )
        suppressWarnings(system2(curl_bin, args = args))
        if (es_html_error(destino)) {
          file.remove(destino)
          break
        }
        sz_act <- if (file.exists(destino)) file.size(destino) else 0
        if (archivo_integro(destino, tam_remoto)) break
        
        if (sz_act > sz_prev) {
          sin_avance <- 0L
          if (!is.na(tam_remoto) && tam_remoto > 0) {
            message(sprintf("  Corte del servidor: %.1f / %.1f MB (%.1f%%). Reanudando (intento %d/40)...",
                            sz_act / 1048576, tam_remoto / 1048576, 100 * sz_act / tam_remoto, intento + 1L))
          } else {
            message(sprintf("  Corte del servidor en %.1f MB. Reanudando (intento %d/40)...",
                            sz_act / 1048576, intento + 1L))
          }
        } else {
          sin_avance <- sin_avance + 1L
          if (sin_avance >= 4L) break
        }
        Sys.sleep(2)
      }
    } else {
      tryCatch(suppressWarnings(download.file(url, destino, mode = "wb")), error = function(e) 1L)
    }
    
    if (!archivo_integro(destino, tam_remoto)) {
      message("  Descarga incompleta para ", a, " (se conserva el avance parcial en data_raw/ para reanudar).")
      next
    }
    
    md5 <- unname(tools::md5sum(destino))
    message("MD5 ", a, ": ", md5)
    reg("descarga", paste0("archivo_", a), basename(destino))
    reg("descarga", paste0("md5_", a), md5)
    reg("descarga", paste0("fecha_", a), format(Sys.time(), "%Y-%m-%d %H:%M"))
    return(destino)
  }
  NA_character_
}

filtrar_cusco <- function(dt, patron) {
  cols <- grep(patron, names(dt), value = TRUE)
  stopifnot(length(cols) > 0)
  message("Filtro Cusco sobre columnas: ", paste(cols, collapse = ", "))
  es <- Reduce(`|`, lapply(cols, function(v) {
    x <- limpiar(trimws(dt[[v]]))
    (x %in% c("08", "8") | grepl("CUSCO", x)) %in% TRUE
  }))
  dt[es]
}

clasif_nivel <- function(txt) fcase(
  str_detect(txt, "GOBIERNOS? LOCALES?"),     "Local",
  str_detect(txt, "GOBIERNOS? REGIONALES?"),  "Regional",
  default = "Nacional/otro")

clasif_fuente <- function(txt) fcase(
  str_detect(txt, "RECURSOS ORDINARIOS"),              "recursos_ordinarios",
  str_detect(txt, "DIRECTAMENTE RECAUDADOS"),          "recursos_directamente_recaudados",
  str_detect(txt, "OPERACIONES OFICIALES DE CREDITO"), "operaciones_oficiales_credito",
  str_detect(txt, "DONACIONES Y TRANSFERENCIAS"),      "donaciones_transferencias",
  str_detect(txt, "RECURSOS DETERMINADOS"),            "recursos_determinados",
  default = "otra")

marca_rubro18 <- function(dt) {
  cols <- grep("rubro", names(dt), value = TRUE)
  if (length(cols) == 0) stop("No hay columna de rubro: no se puede identificar el canon (rubro 18).")
  Reduce(`|`, lapply(cols, function(v) {
    x <- limpiar(trimws(dt[[v]]))
    grepl("^18([^0-9]|$)|CANON Y SOBRECANON", x) %in% TRUE
  }))
}

# Codigo de provincia/distrito (columna cuyos valores son solo 1-2 digitos)
cod_col <- function(dt, prefijo, prefer = NULL) {
  cand <- grep(paste0("^", prefijo), names(dt), value = TRUE)
  if (!is.null(prefer)) { p <- grep(prefer, cand, value = TRUE); if (length(p)) cand <- p }
  es_cod <- vapply(cand, function(v) {
    x <- trimws(dt[[v]]); x <- x[!is.na(x) & x != ""]
    length(x) > 0 && all(grepl("^[0-9]{1,2}$", x))
  }, logical(1))
  if (!any(es_cod)) stop("No halle columna de codigo para '", prefijo, "'. Columnas: ",
                         paste(names(dt), collapse = ", "))
  cand[es_cod][1]
}
construir_ubigeo <- function(dt, prefer = NULL) {
  cp <- cod_col(dt, "provincia", prefer); cd <- cod_col(dt, "distrito", prefer)
  message("Codigos MEF usados para ubigeo: ", cp, " / ", cd)
  paste0("08", sprintf("%02d", as.integer(dt[[cp]])), sprintf("%02d", as.integer(dt[[cd]])))
}

# ---------------------------------------------------------------------
# 3. DESCARGA
# ---------------------------------------------------------------------
ruta_ing <- bajar(ARCH_ING)
if (is.na(ruta_ing)) stop("No se pudo bajar ", ARCH_ING, ". Descargalo del portal y copialo a data_raw/.")
ruta_gas <- bajar(ARCH_GASTO_CAND)
if (is.na(ruta_gas)) stop("No se pudo bajar el archivo de gasto completo. Probados: ",
                          paste(ARCH_GASTO_CAND, collapse = ", "),
                          ". Vuelve a correr el script para reanudar o copialo a data_raw/.")

# ---------------------------------------------------------------------
# 4. INGRESOS: canon y financiamiento (Cusco, todos los niveles)
# ---------------------------------------------------------------------
procesar_ingreso <- function(ruta) {
  message("\n=== INGRESOS ", ANIO, " ===")
  ing <- fread(ruta, colClasses = "character", encoding = ENC, showProgress = TRUE)
  setnames(ing, make_clean_names(names(ing)))
  message("Columnas detectadas:\n", paste(names(ing), collapse = " | "))
  reg("ingreso", "filas_pais", nrow(ing))
  chequear_utf8(ing, "ingreso")
  nm_orig <- names(ing)
  
  ing <- filtrar_cusco(ing, "^departamento")
  reg("ingreso", "filas_cusco", nrow(ing)); message("Filas Cusco: ", nrow(ing))
  
  # duplicados (exactos, sobre todas las columnas)
  nd <- sum(duplicated(ing)); reg("ingreso", "filas_duplicadas", nd)
  message("Filas duplicadas exactas: ", nd)
  if (ELIMINAR_DUP && nd > 0) ing <- unique(ing)
  
  cols_txt <- names(ing)[sapply(ing, function(x) any(grepl("[A-Za-z]", head(x, 500))))]
  
  # fuente de financiamiento, rubro 18, nivel de gobierno
  cols_fuente <- grep("fuente", names(ing), value = TRUE)
  if (length(cols_fuente) == 0) stop("No halle columna de fuente de financiamiento")
  ing[, fuente_fin  := clasif_fuente(limpiar(pegar(ing, cols_fuente)))]
  ing[, es_rubro18  := marca_rubro18(ing)]
  cols_nivel <- grep("^nivel", names(ing), value = TRUE)
  if (length(cols_nivel) == 0) stop("No halle columna de nivel de gobierno")
  ing[, nivel_gob := clasif_nivel(limpiar(pegar(ing, cols_nivel)))]
  
  # tipo de canon (solo dentro del rubro 18)
  ing[, tipo_canon := "No canon"]
  idx <- which(ing$es_rubro18)
  if (length(idx) > 0) {
    txt <- limpiar(do.call(paste, c(as.list(ing[idx, ..cols_txt]), sep = " | ")))
    ing[idx, tipo_canon := fcase(
      str_detect(txt, "CANON (Y SOBRECANON )?MINERO|SOBRECANON MINERO"),       "Canon minero",
      str_detect(txt, "CANON (Y SOBRECANON )?GASIFERO"),                       "Canon gasifero",
      str_detect(txt, "CANON (Y SOBRECANON )?HIDROENERGETICO"),                "Canon hidroenergetico",
      str_detect(txt, "CANON (Y SOBRECANON )?PETROLERO|SOBRECANON PETROLERO"), "Canon petrolero",
      str_detect(txt, "CANON (Y SOBRECANON )?FORESTAL"),                       "Canon forestal",
      str_detect(txt, "CANON (Y SOBRECANON )?PESQUERO"),                       "Canon pesquero",
      str_detect(txt, "REGALIA MINERA"),                                       "Regalia minera",
      default = "Otros rubro 18")]
  }
  t1 <- as.data.table(table(fuente_fin = ing$fuente_fin, nivel_gob = ing$nivel_gob))
  t2 <- as.data.table(table(tipo_canon = ing$tipo_canon, nivel_gob = ing$nivel_gob))
  print(t1); print(t2)                       # <- REVISA que tenga sentido
  fwrite(t1, "data_clean/control_fuente_por_nivel.csv")
  fwrite(t2, "data_clean/control_tipocanon_por_nivel.csv")
  
  # monto: detectar columna y validar (priorizando acumulado anual)
  if (!is.null(COL_MONTO_MANUAL) && COL_MONTO_MANUAL %in% nm_orig) {
    COL_MONTO <- COL_MONTO_MANUAL
  } else if ("monto_recaudado_anual" %in% nm_orig) {
    COL_MONTO <- "monto_recaudado_anual"
  } else {
    cand <- grep("^monto_recaud|^recaudad", nm_orig, value = TRUE)
    if (length(cand) >= 1) {
      COL_MONTO <- cand[1]
    } else {
      n <- length(nm_orig)
      if (n < 15) stop("Estructura inesperada; define COL_MONTO_MANUAL.")
      COL_MONTO <- nm_orig[n]
      s    <- head(ing, 1000)
      tot  <- num(s[[nm_orig[n]]])
      suma <- rowSums(sapply(nm_orig[(n - 12):(n - 1)], function(v) num(s[[v]])), na.rm = TRUE)
      ok   <- mean(abs(tot - suma) < 0.05 + 1e-6 * abs(tot), na.rm = TRUE)
      message("Validacion monto (ultima col = suma 12 meses): ", round(100 * ok), "% de filas")
      reg("ingreso", "validacion_monto_pct", round(100 * ok))
      if (ok < 0.95) stop("La ultima columna NO coincide con la suma de 12 meses. Define COL_MONTO_MANUAL.")
    }
  }
  col_pim <- grep("pim", nm_orig, value = TRUE)[1]
  message("Columna de monto: ", COL_MONTO, " | PIM: ", col_pim)
  reg("ingreso", "columna_monto", COL_MONTO)
  ing[, monto := num(get(COL_MONTO))]
  ing[, pim   := if (is.na(col_pim)) NA_real_ else num(get(col_pim))]
  
  reg("ingreso", "monto_na",       sum(is.na(ing$monto)))
  reg("ingreso", "monto_negativo", sum(ing$monto < 0, na.rm = TRUE))   # extornos
  reg("ingreso", "monto_cero",     sum(ing$monto == 0, na.rm = TRUE))
  ing <- ing[!is.na(monto)]
  
  ing[, ubigeo := construir_ubigeo(ing)]
  cols_geo <- grep("^(departamento|provincia|distrito)", names(ing), value = TRUE)
  res <- ing[, .(monto = sum(monto), pim = sum(pim, na.rm = TRUE)),
             by = c(cols_geo, "ubigeo", "nivel_gob", "fuente_fin", "tipo_canon")]
  res[, anio := ANIO]
  attr(res, "cols_geo") <- cols_geo
  res
}
ing <- procesar_ingreso(ruta_ing)
cols_geo <- attr(ing, "cols_geo")

# ---------------------------------------------------------------------
# 5. GASTO: PIM y devengado de inversion (Cusco, Local y Regional)
# ---------------------------------------------------------------------
procesar_gasto <- function(ruta) {
  message("\n=== GASTO ", ANIO, " ===")
  hdr   <- names(fread(ruta, nrows = 0, encoding = ENC))
  hdr_c <- make_clean_names(hdr)
  message("Columnas del archivo de gasto:\n", paste(hdr_c, collapse = " | "))
  patron <- paste0("^(departamento|provincia|distrito|nivel|fuente|rubro|generica|",
                   "categoria_gasto|tipo_act|producto_proyecto|mes|monto_pim|monto_devengado)")
  sel <- hdr[grepl(patron, hdr_c)]
  gas <- fread(ruta, select = sel, colClasses = "character", encoding = ENC, showProgress = TRUE)
  setnames(gas, make_clean_names(names(gas)))
  reg("gasto", "filas_pais", nrow(gas))
  chequear_utf8(gas, "gasto")
  
  # si el archivo trae una dimension mes, el PIM no se puede sumar
  cm <- grep("^mes", names(gas), value = TRUE)
  if (length(cm) > 0 && uniqueN(gas[[cm[1]]]) > 1)
    stop("El archivo de gasto tiene filas por mes ('", cm[1], "'): sumar el PIM lo multiplicaria. ",
         "Usa el PIM del ultimo mes y el devengado acumulado antes de agregar.")
  
  pick <- function(exacto, pat) {
    if (exacto %in% names(gas)) return(exacto)
    m <- grep(pat, names(gas), value = TRUE)
    if (length(m) == 1) return(m)
    stop("No pude identificar la columna '", exacto, "'. Candidatas: ", paste(m, collapse = ", "))
  }
  col_pim <- pick("monto_pim", "^monto_pim")
  col_dev <- if ("monto_devengado_anual" %in% names(gas)) "monto_devengado_anual" else pick("monto_devengado", "^monto_devengado")
  reg("gasto", "columnas_monto", paste(col_pim, col_dev, sep = " / "))
  
  # filtro por ubicacion de la EJECUTORA (no de la meta del proyecto)
  pat_dpto <- if (any(grepl("^departamento.*ejec", names(gas)))) "^departamento.*ejec" else "^departamento"
  gas <- filtrar_cusco(gas, pat_dpto)
  reg("gasto", "filas_cusco", nrow(gas)); message("Filas Cusco: ", nrow(gas))
  if (nrow(gas) == 0) {
    stop("0 filas para Cusco en el archivo de gasto. Verifica que el CSV en data_raw/ este completo.")
  }
  nd <- sum(duplicated(gas)); reg("gasto", "filas_duplicadas", nd)
  message("Filas duplicadas exactas: ", nd)
  if (ELIMINAR_DUP && nd > 0) gas <- unique(gas)
  
  cols_nivel <- grep("^nivel", names(gas), value = TRUE)
  if (length(cols_nivel) == 0) stop("No halle columna de nivel de gobierno en gasto")
  gas[, nivel_gob := clasif_nivel(limpiar(pegar(gas, cols_nivel)))]
  gas <- gas[nivel_gob %in% c("Local", "Regional")]
  
  gas[, pim := num(get(col_pim))]
  gas[, dev := num(get(col_dev))]
  reg("gasto", "pim_na", sum(is.na(gas$pim))); reg("gasto", "dev_na", sum(is.na(gas$dev)))
  reg("gasto", "dev_negativo", sum(gas$dev < 0, na.rm = TRUE))
  gas <- gas[!is.na(pim) & !is.na(dev)]
  
  cols_fuente <- grep("fuente", names(gas), value = TRUE)
  gas[, fuente_fin := if (length(cols_fuente)) clasif_fuente(limpiar(pegar(gas, cols_fuente))) else NA_character_]
  gas[, rub18 := marca_rubro18(gas)]
  
  # --- definiciones de inversion ---
  cols_gen <- grep("^generica", names(gas), value = TRUE)
  gas[, inv_g26 := if (length(cols_gen)) Reduce(`|`, lapply(cols_gen, function(v) {
    x <- trimws(gas[[v]]); (x == "6" | grepl("ACTIVOS NO FINANCIEROS", limpiar(x))) %in% TRUE
  })) else NA]
  col_ta <- grep("^tipo_act", names(gas), value = TRUE)[1]
  col_pp <- grep("^producto_proyecto", names(gas), value = TRUE)[1]
  gas[, inv_proy := if (!is.na(col_ta)) grepl("PROYECTO", limpiar(get(col_ta))) %in% TRUE else
    if (!is.na(col_pp)) grepl("^2[0-9]{6}", trimws(get(col_pp))) else NA]
  gas[, proy_id := if (!is.na(col_pp)) get(col_pp) else NA_character_]
  cols_cat <- grep("^categoria_gasto", names(gas), value = TRUE)
  gas[, cat_corr := if (length(cols_cat)) Reduce(`|`, lapply(cols_cat, function(v) {
    x <- trimws(gas[[v]]); (x == "5" | grepl("GASTO CORRIENTE", limpiar(x))) %in% TRUE
  })) else NA]
  reg("gasto", "filas_inv_proy", sum(gas$inv_proy %in% TRUE))
  reg("gasto", "filas_inv_g26",  sum(gas$inv_g26  %in% TRUE))
  message("Filas de inversion: proyecto=", sum(gas$inv_proy %in% TRUE),
          " | generica 2.6=", sum(gas$inv_g26 %in% TRUE))
  if (sum(gas$inv_proy %in% TRUE) == 0) warning("No se identificaron proyectos; revisa tipo_act/producto_proyecto.")
  
  agg <- function(dt, by) dt[, .(
    pim_total_gasto = sum(pim), dev_total_gasto = sum(dev),
    pim_inv_proy = sum(pim[inv_proy %in% TRUE]), dev_inv_proy = sum(dev[inv_proy %in% TRUE]),
    pim_inv_g26  = sum(pim[inv_g26  %in% TRUE]), dev_inv_g26  = sum(dev[inv_g26  %in% TRUE]),
    pim_inv_proy_canon = sum(pim[inv_proy %in% TRUE & rub18]),
    dev_inv_proy_canon = sum(dev[inv_proy %in% TRUE & rub18]),
    pim_inv_g26_canon  = sum(pim[inv_g26  %in% TRUE & rub18]),
    dev_inv_g26_canon  = sum(dev[inv_g26  %in% TRUE & rub18]),
    pim_corriente = sum(pim[cat_corr %in% TRUE]), dev_corriente = sum(dev[cat_corr %in% TRUE]),
    n_proyectos = if (is.na(col_pp)) NA_integer_ else
      uniqueN(proy_id[inv_proy %in% TRUE & pim > 0])
  ), by = by]
  
  loc <- gas[nivel_gob == "Local"]
  if (nrow(loc) == 0) {
    stop("0 filas de Gobiernos Locales en Cusco: el archivo de gasto en data_raw/ esta incompleto ",
         "(se corto antes de llegar a municipalidades). Vuelve a correr para reanudar la descarga.")
  }
  loc[, ubigeo := construir_ubigeo(loc, prefer = "ejec")]
  list(local = agg(loc, "ubigeo"), regional = agg(gas[nivel_gob == "Regional"], "nivel_gob"))
}
gas <- procesar_gasto(ruta_gas)

# ---------------------------------------------------------------------
# 6. POBLACION (INEI) Y CRUCE
# ---------------------------------------------------------------------
# Lectura reproducible del cuadro oficial INEI con encabezado en dos filas.
# Lee el anio solicitado, nunca el primer campo llamado "Poblacion".
cargar_poblacion <- function(candidatos = character(), anio = 2025L) {
  stopifnot(requireNamespace("readxl", quietly = TRUE),
            requireNamespace("data.table", quietly = TRUE),
            requireNamespace("stringi", quietly = TRUE))
  # Priorizar el Excel original incluido en data_raw.
  excels <- list.files("data_raw", pattern = "poblacion.*2018.2026.*\\.xlsx$",
                       ignore.case = TRUE, full.names = TRUE)
  rutas <- unique(c(excels, candidatos[file.exists(candidatos)]))
  if (length(rutas) == 0L) {
    stop("No se encuentra el Excel de poblacion INEI 2018-2026 en data_raw/.")
  }
  ruta <- rutas[1L]
  if (length(excels) > 1L) stop("Hay varios Excel INEI candidatos. Conserva solo el oficial utilizado.")
  normalizar <- function(x) {
    x <- trimws(stringi::stri_trans_general(as.character(x), "Latin-ASCII"))
    toupper(gsub("[[:space:]]+[0-9]+/[[:space:]]*$", "", x))
  }
  entero_estricto <- function(x) {
    x <- trimws(as.character(x))
    x <- gsub("[[:space:],]", "", x)
    out <- rep(NA_real_, length(x))
    ok <- !is.na(x) & grepl("^[0-9]+(\\.0+)?$", x)
    out[ok] <- as.numeric(x[ok])
    out
  }
  if (grepl("\\.xlsx?$", ruta, ignore.case = TRUE)) {
    hojas <- readxl::excel_sheets(ruta)
    encontrado <- FALSE
    for (h in hojas) {
      m <- as.matrix(suppressMessages(readxl::read_excel(ruta, sheet = h,
                             col_names = FALSE, col_types = "text")))
      m[] <- trimws(m)
      cab <- which(apply(m, 1, function(x) any(toupper(x) == "UBIGEO", na.rm = TRUE)))
      if (!length(cab)) next
      i <- cab[1L]
      u <- which(toupper(m[i, ]) == "UBIGEO")
      if (length(u) != 1L || u >= ncol(m)) next
      # El Excel tiene "Poblacion proyectada" en la fila superior
      # y los nueve anios en la siguiente; buscar 2025 como celda exacta.
      enc <- m[i:min(nrow(m), i + 3L), , drop = FALSE]
      xy <- which(enc == as.character(anio), arr.ind = TRUE)
      if (!nrow(xy)) next
      cols <- unique(xy[, "col"])
      if (length(cols) != 1L) stop("Columna anual ambigua en la hoja ", h)
      col_p <- cols[1L]
      if (col_p <= u + 1L) stop("La columna anual no corresponde a poblacion.")
      tabla <- data.table::data.table(
        ubigeo = m[, u], etiqueta = normalizar(m[, u + 1L]),
        poblacion = entero_estricto(m[, col_p]))
      encontrado <- TRUE
      break
    }
    if (!encontrado) stop("No se identifico una columna exacta para el anio ", anio, " en ", ruta)
    tabla <- tabla[!is.na(ubigeo) & grepl("^08[0-9]{4}$", ubigeo)]
    provincias <- tabla[substr(ubigeo, 3L, 4L) != "00" & substr(ubigeo, 5L, 6L) == "00"]
    ref <- setNames(provincias$etiqueta, substr(provincias$ubigeo, 1L, 4L))
    pob <- tabla[substr(ubigeo, 5L, 6L) != "00",
                 .(ubigeo, provincia_inei = unname(ref[substr(ubigeo, 1L, 4L)]),
                   distrito_inei = etiqueta, poblacion)]
  } else {
    # Alternativa para un CSV depurado con UBIGEO, provincia, distrito y anio exacto.
    d <- data.table::fread(ruta, colClasses = "character")
    data.table::setnames(d, tolower(trimws(names(d))))
    ub <- match("ubigeo", names(d))
    pr <- grep("^provincia", names(d))
    di <- grep("^distrito", names(d))
    co <- which(names(d) %in% c(as.character(anio), paste0("poblacion_", anio)))
    if (!length(co) && grepl(paste0("_",anio,"\\.csv$"), basename(ruta))) co <- match("poblacion", names(d))
    if (anyNA(c(ub,pr,di,co)) || length(pr)!=1L || length(di)!=1L || length(co)!=1L)
      stop("CSV debe indicar explicitamente el anio de poblacion y los campos ubigeo, provincia y distrito.")
    pob <- data.table::data.table(ubigeo = trimws(d[[ub]]),
      provincia_inei = normalizar(d[[pr]]), distrito_inei = normalizar(d[[di]]),
      poblacion = entero_estricto(d[[co]]))
    pob <- pob[!is.na(ubigeo) & grepl("^08[0-9]{4}$", ubigeo) & substr(ubigeo, 5L, 6L) != "00"]
  }
  data.table::setorder(pob, ubigeo)
  stopifnot("Se esperaban 116 distritos" = nrow(pob) == 116L,
            "UBIGEO duplicado" = !anyDuplicated(pob$ubigeo),
            "Se esperaban 13 provincias" = length(unique(pob$provincia_inei)) == 13L,
            "Poblacion no valida" = all(is.finite(pob$poblacion) & pob$poblacion > 0),
            "Provincia no valida" = all(!is.na(pob$provincia_inei)))
  # El total observado en el Excel original de esta entrega es 1,406,165.
  # Si el archivo cambia, no continuar silenciosamente con otro total.
  if (anio == 2025L && sum(pob$poblacion) != 1406165)
    stop("La poblacion total no coincide con el Excel INEI 2025 validado (1406165).")
  attr(pob, "fuente") <- ruta
  message("Poblacion INEI ", anio, ": ", nrow(pob), " distritos; total = ", sum(pob$poblacion))
  pob
}

pob <- cargar_poblacion(ARCH_POB_CAND, ANIO)
reg("poblacion", "fuente", attr(pob, "fuente"))
reg("poblacion", "md5", unname(tools::md5sum(attr(pob, "fuente"))))
reg("poblacion", "anio", ANIO)
reg("poblacion", "total_habitantes", sum(pob$poblacion))

sin_pob <- setdiff(ing[nivel_gob == "Local", unique(ubigeo)], pob$ubigeo)
message("Ubigeos locales de ingresos sin poblacion INEI: ", length(sin_pob),
        if (length(sin_pob)) paste0(" -> ", paste(sin_pob, collapse = ", ")) else "")
reg("cruce", "ubigeos_ingreso_sin_poblacion", length(sin_pob))

# ---------------------------------------------------------------------
# 7. TABLAS FINALES
# ---------------------------------------------------------------------
todo <- merge(ing, pob, by = "ubigeo", all.x = TRUE)
todo[nivel_gob != "Local", c("provincia_inei", "distrito_inei", "poblacion") := NA]

# (a) canon por tipo
canon <- todo[tipo_canon != "No canon", .(canon_soles = sum(monto)),
              by = c(cols_geo, "ubigeo", "anio", "nivel_gob", "tipo_canon",
                     "provincia_inei", "distrito_inei", "poblacion")]
canon[, `:=`(log_canon    = fifelse(canon_soles > 0, log(canon_soles), NA_real_),
             log1p_canon  = log1p(pmax(canon_soles, 0)),
             canon_pc     = fifelse(nivel_gob == "Local" & !is.na(poblacion), canon_soles / poblacion, NA_real_))]
canon[, log_canon_pc := fifelse(canon_pc > 0, log(canon_pc), NA_real_)]

# (b) financiamiento por fuente
financ <- todo[, .(recaudado_soles = sum(monto), pim_soles = sum(pim)),
               by = c(cols_geo, "ubigeo", "anio", "nivel_gob", "fuente_fin",
                      "provincia_inei", "distrito_inei", "poblacion")]
financ[, recaudado_pc := fifelse(nivel_gob == "Local" & !is.na(poblacion), recaudado_soles / poblacion, NA_real_)]
financ[, `:=`(log_recaudado    = fifelse(recaudado_soles > 0, log(recaudado_soles), NA_real_),
              log_recaudado_pc = fifelse(recaudado_pc > 0, log(recaudado_pc), NA_real_))]

# (c) PANEL MUNICIPAL 2025 (una fila por municipalidad/ubigeo; base de la Fase 2)
loc_ing <- ing[nivel_gob == "Local"]
p_ing <- loc_ing[, .(
  financ_total_recaudado = sum(monto), financ_total_pim = sum(pim, na.rm = TRUE),
  canon_total    = sum(monto[startsWith(tipo_canon, "Canon")]),
  regalia_minera = sum(monto[tipo_canon == "Regalia minera"]),
  rubro18_total  = sum(monto[tipo_canon != "No canon"])), by = ubigeo]
fin_f <- dcast(loc_ing, ubigeo ~ fuente_fin, value.var = "monto", fun.aggregate = sum, fill = 0)
setnames(fin_f, setdiff(names(fin_f), "ubigeo"), paste0("fin_", setdiff(names(fin_f), "ubigeo")))
p_ing <- merge(p_ing, fin_f, by = "ubigeo")
if (!"fin_recursos_directamente_recaudados" %in% names(p_ing)) p_ing[, fin_recursos_directamente_recaudados := 0]

panel <- merge(pob, p_ing, by = "ubigeo", all = TRUE)
panel <- merge(panel, gas$local, by = "ubigeo", all.x = TRUE)
panel[, `:=`(anio = ANIO,
             tipo_muni = fifelse(substr(ubigeo, 5, 6) == "01", "Provincial", "Distrital"))]

# canon y dependencia
panel[, canon_mas_regalia := canon_total + regalia_minera]
panel[, `:=`(
  recibe_canon  = canon_mas_regalia > 0,
  share_canon   = fifelse(financ_total_recaudado > 0, canon_total / financ_total_recaudado, NA_real_),
  financ_pc     = financ_total_recaudado / poblacion,
  canon_pc      = canon_total / poblacion,
  canon_reg_pc  = canon_mas_regalia / poblacion,
  rdr_pc        = fin_recursos_directamente_recaudados / poblacion,
  autonomia_fiscal = fifelse(financ_total_recaudado > 0,
                             fin_recursos_directamente_recaudados / financ_total_recaudado, NA_real_))]
panel[, `:=`(log_financ_pc      = fifelse(financ_pc > 0, log(financ_pc), NA_real_),
             log_canon_pc       = fifelse(canon_pc > 0, log(canon_pc), NA_real_),
             log1p_canon_pc     = log1p(pmax(canon_pc, 0)),
             log1p_canon_reg_pc = log1p(pmax(canon_reg_pc, 0)))]

# ejecucion (Devengado / PIM). Si PIM = 0 la ejecucion no esta definida (NA)
ej <- function(d, p) fifelse(p > 0, d / p, NA_real_)
panel[, `:=`(
  ejec_inv_proy = ej(dev_inv_proy, pim_inv_proy), ejec_inv_g26 = ej(dev_inv_g26, pim_inv_g26),
  ejec_corriente = ej(dev_corriente, pim_corriente))]
panel[, `:=`(pim_inv = get(paste0("pim_inv_", INV_DEF)), dev_inv = get(paste0("dev_inv_", INV_DEF)),
             pim_inv_canon = get(paste0("pim_inv_", INV_DEF, "_canon")),
             dev_inv_canon = get(paste0("dev_inv_", INV_DEF, "_canon")))]
panel[, `:=`(ejec_inv = ej(dev_inv, pim_inv), ejec_inv_canon = ej(dev_inv_canon, pim_inv_canon),
             pim_inv_pc = pim_inv / poblacion)]

# banderas de calidad y atipicos (se MARCAN, no se eliminan)
atip <- function(x, k = K_IQR) {
  if (all(is.na(x))) return(rep(FALSE, length(x)))
  q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- q[2] - q[1]
  (x < q[1] - k * i | x > q[2] + k * i) %in% TRUE
}
panel[, `:=`(pim_inv_cero    = pim_inv %in% 0 | is.na(pim_inv),
             ejec_inv_mayor1 = (ejec_inv > 1) %in% TRUE,
             atip_financ_pc  = atip(log1p(pmax(financ_pc, 0))),
             atip_canon_pc   = atip(log1p(pmax(canon_pc, 0))),
             atip_pim_inv_pc = atip(log1p(pmax(pim_inv_pc, 0))),
             atip_ejec_inv   = atip(ejec_inv))]
setorder(panel, ubigeo)
stopifnot(!anyDuplicated(panel$ubigeo))

for (v in c("pim_inv_cero", "ejec_inv_mayor1", "atip_financ_pc", "atip_canon_pc",
            "atip_pim_inv_pc", "atip_ejec_inv"))
  reg("panel", paste0("n_", v), sum(panel[[v]], na.rm = TRUE))
reg("panel", "n_municipalidades", nrow(panel))
reg("panel", "n_sin_ingresos", sum(is.na(panel$financ_total_recaudado)))
reg("panel", "n_sin_gasto", sum(is.na(panel$pim_total_gasto)))
reg("panel", "n_sin_poblacion", sum(is.na(panel$poblacion)))
reg("panel", "n_con_canon", sum(panel$recibe_canon, na.rm = TRUE))

# (d) contexto del Gobierno Regional (una fila)
reg_ing <- ing[nivel_gob == "Regional", .(canon_total = sum(monto[startsWith(tipo_canon, "Canon")]),
                                          regalia_minera = sum(monto[tipo_canon == "Regalia minera"]),
                                          financ_total_recaudado = sum(monto))]
region <- cbind(data.table(anio = ANIO, nivel_gob = "Regional"), reg_ing,
                gas$regional[, !"nivel_gob"])
region[, ejec_inv := ej(get(paste0("dev_inv_", INV_DEF)), get(paste0("pim_inv_", INV_DEF)))]

# controles rapidos (compara con Transparencia Economica / Consulta Amigable del MEF)
message("\n=== CONTROLES (gobiernos locales de Cusco, ", ANIO, ") ===")
print(panel[, .(n_municipalidades = .N, canon_total = sum(canon_total, na.rm = TRUE),
                financ_total = sum(financ_total_recaudado, na.rm = TRUE),
                pim_inv = sum(pim_inv, na.rm = TRUE), dev_inv = sum(dev_inv, na.rm = TRUE),
                ejec_inv_global = sum(dev_inv, na.rm = TRUE) / sum(pim_inv, na.rm = TRUE))])
print(summary(panel[, .(ejec_inv, canon_pc, autonomia_fiscal, share_canon)]))

# ---------------------------------------------------------------------
# 8. EXPORTAR (CSV, RDS y Excel)
# ---------------------------------------------------------------------
sfx <- as.character(ANIO)
fwrite(canon,  sprintf("data_clean/canon_cusco_%s.csv", sfx))
fwrite(financ, sprintf("data_clean/financiamiento_cusco_%s.csv", sfx))
fwrite(panel,  sprintf("data_clean/panel_municipal_cusco_%s.csv", sfx))
fwrite(region, sprintf("data_clean/region_cusco_%s.csv", sfx))
saveRDS(list(canon = canon, financ = financ, panel = panel, region = region),
        sprintf("data_clean/base_cusco_%s.rds", sfx))
write_xlsx(list(panel_municipal = panel, canon = canon, financiamiento = financ, region = region),
           sprintf("data_clean/base_cusco_%s.xlsx", sfx))

# ---------------------------------------------------------------------
# 9. DISENO MUESTRAL
#    Registros administrativos (censo de entidades), no encuesta: NO hay
#    factores de expansion ni svyset/survey. Cada fila pesa 1.
#    Montos en soles CORRIENTES de 2025 (un solo ano: no requiere deflactar).
# ---------------------------------------------------------------------

# ---------------------------------------------------------------------
# 10. DICCIONARIO DE VARIABLES (se genera desde las tablas reales)
# ---------------------------------------------------------------------
F_MEF  <- "MEF - Datos Abiertos (Ingreso Recaudado / Gasto)"
F_INEI <- "INEI - Poblacion total proyectada por distrito, al 30 de junio"
F_CALC <- "Calculo propio (MEF / INEI)"
S <- "soles corrientes 2025"
m <- function(v, e, u, f) data.table(variable = v, etiqueta = e, unidad = u, fuente = f)
meta <- rbindlist(list(
  m("ubigeo", "Codigo ubigeo de 6 digitos (08 + provincia + distrito)", "codigo", F_CALC),
  m("anio", "Ano fiscal", "ano", F_MEF),
  m("nivel_gob", "Nivel de gobierno: Local / Regional / Nacional/otro", "categoria", F_MEF),
  m("tipo_muni", "Municipalidad Provincial (distrito capital, ubigeo termina en 01) o Distrital", "categoria", F_CALC),
  m("provincia_inei", "Provincia segun INEI", "texto", F_INEI),
  m("distrito_inei", "Distrito segun INEI", "texto", F_INEI),
  m("poblacion", "Poblacion proyectada al 30 de junio", "habitantes", F_INEI),
  m("fuente_fin", "Fuente de financiamiento (5 fuentes MEF + otra)", "categoria", F_MEF),
  m("tipo_canon", "Tipo de canon o regalia dentro del rubro 18", "categoria", F_MEF),
  m("canon_soles", "Canon/regalia recaudado (suma anual)", S, F_MEF),
  m("log_canon", "log natural de canon_soles (NA si <= 0)", "log(soles)", F_CALC),
  m("log1p_canon", "log(1 + canon_soles)", "log(soles)", F_CALC),
  m("canon_pc", "Canon per capita (solo gobiernos locales)", "soles por habitante", F_CALC),
  m("log_canon_pc", "log natural de canon_pc (NA si <= 0)", "log(soles por hab.)", F_CALC),
  m("recaudado_soles", "Ingreso recaudado (suma anual)", S, F_MEF),
  m("pim_soles", "PIM de ingresos", S, F_MEF),
  m("log_recaudado", "log natural de recaudado_soles", "log(soles)", F_CALC),
  m("recaudado_pc", "Ingreso recaudado per capita (solo locales)", "soles por habitante", F_CALC),
  m("log_recaudado_pc", "log natural de recaudado_pc", "log(soles por hab.)", F_CALC),
  m("financ_total_recaudado", "Financiamiento total recaudado por la municipalidad (todas las fuentes)", S, F_MEF),
  m("financ_total_pim", "PIM de ingresos total", S, F_MEF),
  m("canon_total", "Canon total (minero, gasifero, hidroenergetico, petrolero, forestal, pesquero)", S, F_MEF),
  m("regalia_minera", "Regalia minera", S, F_MEF),
  m("rubro18_total", "Todo el rubro 18 (canon, regalias, renta de aduanas, participaciones)", S, F_MEF),
  m("canon_mas_regalia", "canon_total + regalia_minera (variable principal de transferencia)", S, F_CALC),
  m("recibe_canon", "1 si canon_mas_regalia > 0", "logico", F_CALC),
  m("share_canon", "canon_total / financ_total_recaudado", "proporcion 0-1", F_CALC),
  m("financ_pc", "Financiamiento total per capita", "soles por habitante", F_CALC),
  m("canon_reg_pc", "Canon + regalia per capita", "soles por habitante", F_CALC),
  m("rdr_pc", "Recursos directamente recaudados per capita (proxy de capacidad recaudatoria)", "soles por habitante", F_CALC),
  m("autonomia_fiscal", "Recursos directamente recaudados / financiamiento total (proxy de capacidad de gestion)", "proporcion 0-1", F_CALC),
  m("log_financ_pc", "log natural de financ_pc", "log(soles por hab.)", F_CALC),
  m("log1p_canon_pc", "log(1 + canon_pc)", "log(soles por hab.)", F_CALC),
  m("log1p_canon_reg_pc", "log(1 + canon_reg_pc)", "log(soles por hab.)", F_CALC),
  m("pim_total_gasto", "PIM de gasto total (todas las categorias)", S, F_MEF),
  m("dev_total_gasto", "Devengado de gasto total", S, F_MEF),
  m("pim_inv_proy", "PIM de inversion definida como PROYECTOS", S, F_MEF),
  m("dev_inv_proy", "Devengado de inversion (proyectos)", S, F_MEF),
  m("pim_inv_g26", "PIM de generica 2.6 (adquisicion de activos no financieros)", S, F_MEF),
  m("dev_inv_g26", "Devengado de generica 2.6", S, F_MEF),
  m("pim_inv_proy_canon", "PIM de proyectos financiados con rubro 18", S, F_MEF),
  m("dev_inv_proy_canon", "Devengado de proyectos financiados con rubro 18", S, F_MEF),
  m("pim_inv_g26_canon", "PIM generica 2.6 financiada con rubro 18", S, F_MEF),
  m("dev_inv_g26_canon", "Devengado generica 2.6 financiada con rubro 18", S, F_MEF),
  m("pim_corriente", "PIM de gasto corriente", S, F_MEF),
  m("dev_corriente", "Devengado de gasto corriente", S, F_MEF),
  m("n_proyectos", "Numero de proyectos distintos con PIM > 0 (proxy de tamano de cartera)", "conteo", F_CALC),
  m("pim_inv", "PIM de inversion segun INV_DEF (definicion principal)", S, F_CALC),
  m("dev_inv", "Devengado de inversion segun INV_DEF", S, F_CALC),
  m("pim_inv_canon", "PIM de inversion financiada con rubro 18", S, F_CALC),
  m("dev_inv_canon", "Devengado de inversion financiada con rubro 18", S, F_CALC),
  m("ejec_inv", "VARIABLE DEPENDIENTE: dev_inv / pim_inv (NA si PIM = 0)", "proporcion (0-1, puede superar 1)", F_CALC),
  m("ejec_inv_proy", "Ejecucion de inversion, definicion proyectos", "proporcion", F_CALC),
  m("ejec_inv_g26", "Ejecucion de inversion, definicion generica 2.6", "proporcion", F_CALC),
  m("ejec_inv_canon", "Ejecucion de la inversion financiada con rubro 18", "proporcion", F_CALC),
  m("ejec_corriente", "Ejecucion del gasto corriente (proxy de capacidad administrativa)", "proporcion", F_CALC),
  m("pim_inv_pc", "PIM de inversion per capita", "soles por habitante", F_CALC),
  m("pim_inv_cero", "Bandera: sin PIM de inversion (ejecucion no definida)", "logico", F_CALC),
  m("ejec_inv_mayor1", "Bandera: devengado mayor que PIM (revisar)", "logico", F_CALC),
  m("atip_financ_pc", "Bandera atipico extremo (k x IQR sobre log1p) de financ_pc", "logico", F_CALC),
  m("atip_canon_pc", "Bandera atipico extremo de canon_pc", "logico", F_CALC),
  m("atip_pim_inv_pc", "Bandera atipico extremo de pim_inv_pc", "logico", F_CALC),
  m("atip_ejec_inv", "Bandera atipico extremo de ejec_inv", "logico", F_CALC)
))
describir <- function(v) fcase(
  grepl("^(departamento|provincia|distrito)", v) & !grepl("_inei$", v),
  "Ubicacion de la unidad ejecutora (codigo o nombre) segun MEF",
  startsWith(v, "fin_"), paste("Recaudado por fuente:", sub("^fin_", "", v)),
  default = NA_character_)
tablas <- list(canon = canon, financiamiento = financ, panel = panel, region = region)
tipos <- rbindlist(lapply(names(tablas), function(t)
  data.table(tabla = t, variable = names(tablas[[t]]),
             tipo_dato = vapply(tablas[[t]], function(x) c(character = "texto", numeric = "numerico",
                                                           integer = "entero", logical = "logico")[class(x)[1]], ""))))
dic <- merge(tipos, meta, by = "variable", all.x = TRUE, sort = FALSE)
dic[is.na(etiqueta), etiqueta := describir(variable)]
dic[grepl("^(departamento|provincia|distrito)", variable) & !grepl("_inei$", variable),
    `:=`(unidad = "codigo/texto", fuente = F_MEF)]
dic[startsWith(variable, "fin_"), `:=`(unidad = S, fuente = F_MEF)]
sin_desc <- dic[is.na(etiqueta), unique(variable)]
if (length(sin_desc)) message("OJO, variables sin descripcion (completa en 'meta'): ", paste(sin_desc, collapse = ", "))
dic[is.na(etiqueta), etiqueta := "(completar)"]
dic <- dic[, .(tabla, variable, etiqueta, unidad, tipo_dato, fuente)]
setorder(dic, tabla)

categorias <- rbindlist(list(
  data.table(variable = "nivel_gob", valor = c("Local", "Regional", "Nacional/otro"),
             significado = c("Gobiernos locales (municipalidades)", "Gobierno regional", "Gobierno nacional u otros")),
  data.table(variable = "tipo_muni", valor = c("Provincial", "Distrital"),
             significado = c("Distrito capital de provincia (ubigeo termina en 01)", "Resto de distritos")),
  data.table(variable = "fuente_fin", valor = c("recursos_ordinarios", "recursos_directamente_recaudados",
                                                "operaciones_oficiales_credito", "donaciones_transferencias", "recursos_determinados", "otra"),
             significado = c("RO", "RDR", "ROOC", "Donaciones y transferencias",
                             "Recursos determinados (incluye canon, FONCOMUN, etc.)", "No clasificada")),
  data.table(variable = "tipo_canon", valor = c("Canon minero", "Canon gasifero", "Canon hidroenergetico",
                                                "Canon petrolero", "Canon forestal", "Canon pesquero", "Regalia minera", "Otros rubro 18", "No canon"),
             significado = c(rep("Canon segun clasificador de ingresos", 6), "Regalia minera",
                             "Rubro 18 no clasificado (renta de aduanas, participaciones, etc.)", "Fuera del rubro 18")),
  data.table(variable = "INV_DEF", valor = c("proy", "g26"),
             significado = c("Inversion = proyectos (tipo actividad/proyecto)", "Inversion = generica 2.6"))
))

write_xlsx(list(diccionario = dic, categorias = categorias, bitacora = BIT),
           "diccionario_variables.xlsx")
fwrite(BIT, "data_clean/bitacora_fase1.csv")
writeLines(capture.output(sessionInfo()), "data_clean/sessionInfo.txt")
message("\nListo. Revisa: diccionario_variables.xlsx, data_clean/bitacora_fase1.csv y los controles de consola.")