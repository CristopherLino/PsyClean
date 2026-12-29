# ============================================================================
# PsyClean 3.0 - LECTURA DEL FORMULARIO
# ============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Texto comparable: sin tildes, mayúsculas, espacios extra ni puntuación final.
# Solo sirve para comparar; nunca reemplaza lo que escribió el participante.
normalizar_texto <- function(x) {
  todos <- as.character(x)
  unicos <- unique(todos)          # se procesa cada respuesta distinta una vez
  x <- stringi::stri_trans_general(unicos, "Latin-ASCII")
  x <- tolower(gsub("[[:space:]\u00a0]+", " ", x))
  x <- trimws(gsub("[.,;:]+$", "", trimws(x)))
  x[!is.na(x) & x == ""] <- NA_character_
  x[match(todos, unicos)]
}

# Vacío = NA o solo espacios
es_vacio <- function(x) is.na(x) | trimws(as.character(x)) == ""

# Lee .xlsx, .xls o .csv. Conserva el texto completo de las preguntas; si dos
# preguntas se llaman igual, agrega " (2)", " (3)"... para distinguirlas.
leer_formulario <- function(ruta, nombre = basename(ruta), hoja = 1) {
  ext <- tolower(tools::file_ext(nombre))
  if (ext %in% c("xlsx", "xls")) {
    df <- readxl::read_excel(ruta, sheet = hoja, guess_max = 1e6,
                             .name_repair = "minimal")
  } else if (ext == "csv") {
    df <- leer_csv(ruta)
  } else {
    stop("Formato no admitido: usa un archivo .xlsx, .xls o .csv.", call. = FALSE)
  }
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (ncol(df) == 0 || nrow(df) == 0) {
    stop("El archivo no tiene respuestas: revisa que sea la hoja correcta.", call. = FALSE)
  }
  names(df) <- nombres_unicos(names(df))
  # Filas y columnas sin nombre completamente vacías (restos de formato de Excel)
  vacia <- vapply(df, function(x) all(es_vacio(x)), logical(1))
  df <- df[, !(vacia & grepl("^Columna sin nombre", names(df))), drop = FALSE]
  llenas <- rowSums(!vapply(df, es_vacio, logical(nrow(df))) |> matrix(nrow = nrow(df))) > 0
  # El ID es el número de fila en el archivo original (la fila 1 son los títulos)
  filas <- which(llenas) + 1L
  df <- df[llenas, , drop = FALSE]
  rownames(df) <- NULL
  attr(df, "fila_original") <- filas
  df
}

leer_csv <- function(ruta) {
  crudo <- readBin(ruta, "raw", file.size(ruta))
  if (length(crudo) == 0) stop("El archivo está vacío.", call. = FALSE)
  if (length(crudo) >= 3 && identical(crudo[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) crudo <- crudo[-(1:3)]
  txt <- rawToChar(crudo)
  Encoding(txt) <- "UTF-8"
  if (!validUTF8(txt)) txt <- iconv(rawToChar(crudo), "windows-1252", "UTF-8")
  con_sep <- function(sep) {
    tryCatch(utils::read.csv(text = txt, sep = sep, check.names = FALSE, encoding = "UTF-8",
                             stringsAsFactors = FALSE, na.strings = c("", "NA"),
                             colClasses = "character"),
             error = function(e) NULL)
  }
  opciones <- Filter(Negate(is.null), lapply(c(",", ";", "\t"), con_sep))
  if (length(opciones) == 0) stop("No se pudo leer el archivo .csv.", call. = FALSE)
  df <- opciones[[which.max(vapply(opciones, ncol, integer(1)))]]
  df[] <- lapply(df, utils::type.convert, as.is = TRUE, tryLogical = FALSE)
  df
}

nombres_unicos <- function(x) {
  x <- trimws(gsub("[[:space:]\u00a0]+", " ", x))
  sin <- is.na(x) | x == ""
  x[sin] <- paste("Columna sin nombre", which(sin))
  usados <- character()
  for (i in seq_along(x)) {
    base <- x[i]; k <- 2
    while (x[i] %in% usados) { x[i] <- paste0(base, " (", k, ")"); k <- k + 1 }
    usados <- c(usados, x[i])
  }
  x
}

# Resumen para la pantalla de carga
resumen_formulario <- function(df) {
  clave <- do.call(paste, c(lapply(df, as.character), sep = "\r"))
  list(
    n_casos = nrow(df),
    n_columnas = ncol(df),
    n_duplicados_exactos = sum(duplicated(clave)),
    vacios = data.frame(
      columna = names(df),
      vacios = vapply(df, function(x) sum(es_vacio(x)), integer(1)),
      distintos = vapply(df, function(x) length(unique(x[!es_vacio(x)])), integer(1)),
      row.names = NULL
    )
  )
}

# "1 caso quedó" / "3 casos quedaron"
cuantos <- function(n, uno, varios) paste(n, if (n == 1) uno else varios)
casos <- function(n) cuantos(n, "caso", "casos")
