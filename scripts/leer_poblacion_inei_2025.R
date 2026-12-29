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
