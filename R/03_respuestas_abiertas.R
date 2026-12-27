# ============================================================================
# PsyClean 3.0 - RESPUESTAS ABIERTAS
# ============================================================================
# Las funciones sugerir_* devuelven una tabla para revisar:
#   original | final | n | confianza ("alta" o "revisar") | motivo
# Nada cambia en la base hasta llamar a aplicar_correcciones().

# "18 años" -> 18; "18 años y 6 meses" -> 18 (años cumplidos).
# Devuelve una tabla con una fila por participante. Nunca elimina casos.
limpiar_edad <- function(x, enteros = TRUE, minimo = 0, maximo = 110) {
  original <- if (is.numeric(x)) format_num(x) else as.character(x)
  t <- normalizar_texto(original)
  num <- "[0-9]+(?:[.,][0-9]+)?"
  sacar <- function(patron) {
    m <- regmatches(t, regexpr(patron, t, perl = TRUE), invert = NA)
    v <- vapply(m, function(p) if (length(p) >= 2 && !is.na(p[2])) p[2] else NA_character_, "")
    suppressWarnings(as.numeric(gsub(",", ".", v)))
  }
  anios <- sacar(paste0(num, "(?=\\s*(anos?|anios?|years?)\\b)"))
  meses <- sacar(paste0(num, "(?=\\s*mes(es)?\\b)"))
  libre <- sacar(num)
  edad <- ifelse(!is.na(anios), anios + ifelse(is.na(meses), 0, meses / 12),
                 ifelse(!is.na(meses), meses / 12, libre))
  n_numeros <- lengths(regmatches(t, gregexpr(num, t, perl = TRUE)))
  estado <- ifelse(is.na(t), "vacía",
            ifelse(is.na(edad), "sin número",
            ifelse(edad < minimo | edad > maximo | grepl("^-", t), "no plausible",
            ifelse(is.na(anios) & is.na(meses) & n_numeros > 1, "ambigua", "ok"))))
  edad[estado != "ok"] <- NA
  if (enteros) edad <- floor(edad + 1e-9)
  data.frame(original = original, edad = edad, estado = estado, stringsAsFactors = FALSE)
}

format_num <- function(x) ifelse(is.na(x), NA_character_, format(x, trim = TRUE, scientific = FALSE, digits = 15, drop0trailing = TRUE) )

conteo_valores <- function(x) {
  x <- as.character(x[!es_vacio(x)])
  if (length(x) == 0) return(data.frame(original = character(), n = integer()))
  tab <- table(x)
  o <- order(-as.integer(tab), names(tab))
  data.frame(original = names(tab)[o], n = as.integer(tab)[o], stringsAsFactors = FALSE)
}

# Agrupa respuestas parecidas y propone como nombre común la más frecuente
sugerir_agrupaciones <- function(x) {
  v <- conteo_valores(x)
  if (nrow(v) == 0) return(cbind(v, final = character(), confianza = character(), motivo = character())[, c(1, 3, 2, 4, 5)])
  v$clave <- normalizar_texto(v$original)
  v$clave[is.na(v$clave)] <- v$original[is.na(v$clave)]

  # 1. Misma respuesta salvo tildes, mayúsculas o espacios
  frec <- tapply(v$n, v$clave, sum)
  representante <- vapply(names(frec), function(k) {
    s <- v[v$clave == k, ]
    limpio <- trimws(gsub("\\s+", " ", s$original))
    tildes <- stringi::stri_count_regex(limpio, "[áéíóúñÁÉÍÓÚÑ]")
    inicial <- grepl("^[[:upper:]]", limpio) & limpio != toupper(limpio)
    limpio[order(-tildes, -inicial, -s$n)][1]
  }, "")
  # "cajamarca" -> "Cajamarca" si las demás respuestas empiezan con mayúscula
  if (mean(grepl("^[[:upper:]]", representante)) >= .5)
    representante[] <- paste0(toupper(substr(representante, 1, 1)), substring(representante, 2))

  # 2. Errores de escritura o texto adicional respecto a una más frecuente
  claves <- names(frec)[order(-frec, nchar(names(frec)), names(frec))]
  destino <- stats::setNames(claves, claves)
  razon <- stats::setNames(rep("", length(claves)), claves)
  for (i in seq_along(claves)[-1]) {
    k <- claves[i]
    if (nchar(k) < 4 || grepl("^[0-9 .,]+$", k)) next
    ant <- claves[seq_len(i - 1)]
    ant <- ant[destino[ant] == ant & nchar(ant) >= 4]
    if (length(ant) == 0) next
    d <- stringdist::stringdist(k, ant, method = "osa")
    tol <- ifelse(pmin(nchar(ant), nchar(k)) >= 9, 2, ifelse(pmin(nchar(ant), nchar(k)) >= 5, 1, 0))
    if (any(d <= tol)) {
      j <- which(d <= tol); destino[k] <- ant[j[which.min(d[j])]]; razon[k] <- "Posible error de escritura"
      next
    }
    contiene <- vapply(ant, function(a) grepl(paste0("(^|[^a-z0-9])\\Q", a, "\\E([^a-z0-9]|$)"), k, perl = TRUE), logical(1))
    if (any(contiene)) { destino[k] <- ant[which(contiene)[1]]; razon[k] <- "Contiene otra respuesta" }
  }
  final <- unname(representante[destino[v$clave]])
  data.frame(
    original = v$original, final = final, n = v$n,
    confianza = ifelse(razon[v$clave] == "", "alta", "revisar"),
    motivo = ifelse(razon[v$clave] != "", razon[v$clave],
                    ifelse(final != v$original, "Tildes, mayúsculas o espacios", "Sin cambio")),
    row.names = NULL, stringsAsFactors = FALSE)
}

DEPARTAMENTOS_PERU <- c("Amazonas", "Áncash", "Apurímac", "Arequipa", "Ayacucho", "Cajamarca", "Callao", "Cusco",
  "Huancavelica", "Huánuco", "Ica", "Junín", "La Libertad", "Lambayeque", "Lima", "Loreto", "Madre de Dios",
  "Moquegua", "Pasco", "Piura", "Puno", "San Martín", "Tacna", "Tumbes", "Ucayali")

# Un departamento escrito igual, dentro de otro texto o con un error de escritura.
# Si el texto menciona dos departamentos, no se asigna ninguno.
buscar_departamento <- function(x) {
  k <- normalizar_texto(x); dep <- normalizar_texto(DEPARTAMENTOS_PERU)
  i <- which(vapply(dep, function(d) grepl(paste0("\\b", d, "\\b"), k), logical(1)))
  if (length(i) == 0) {
    d <- stringdist::stringdist(k, dep, method = "osa")
    i <- which(d <= ifelse(nchar(dep) >= 9, 2, ifelse(nchar(dep) >= 5, 1, 0)))
  }
  if (length(i) == 1) DEPARTAMENTOS_PERU[i] else NA_character_
}

# Catálogos: departamentos del Perú (propio) y los de ThesiStats. Se consulta valor por valor porque las funciones
# originales eliminan filas o fallan si encuentran una respuesta que no conocen.
# tipo: "departamento", "carrera", "universidad", "ciclo" o "tiempo_relacion" (en meses)
sugerir_normalizacion <- function(x, tipo) {
  if (tipo != "departamento" && !requireNamespace("ThesiStats", quietly = TRUE)) stop("Falta instalar el paquete ThesiStats.", call. = FALSE)
  funciones <- list(
    departamento = function(d) buscar_departamento(d$x),
    carrera = function(d) ThesiStats::normalize_carreras(d, col_name = "x")$x_norm,
    universidad = function(d) ThesiStats::normalize_universidades(d, "x")$x_norm,
    ciclo = function(d) ThesiStats::normalize_ciclo(d, "x")$x,
    tiempo_relacion = function(d) ThesiStats::normalize_tiempo_relacion(d, "x")$x_norm)
  f <- funciones[[tipo]]
  if (is.null(f)) stop("Tipo de normalización desconocido: ", tipo, call. = FALSE)
  v <- conteo_valores(x)
  res <- vapply(v$original, function(o) {
    r <- NULL
    utils::capture.output(r <- tryCatch(suppressWarnings(suppressMessages(f(tibble::tibble(x = o)))),
                                        error = function(e) NULL))
    r <- as.character(r)
    if (length(r) != 1 || is.na(r)) NA_character_ else r
  }, "")
  # Sin ningún número no se puede aceptar un tiempo de 0 meses ("nada" -> 0)
  if (tipo == "tiempo_relacion") res[!grepl("[0-9]|\\bun[ao]?\\b", normalizar_texto(v$original))] <- NA
  hallado <- !is.na(res)
  igual <- hallado & normalizar_texto(res) == normalizar_texto(v$original)
  data.frame(original = v$original, final = ifelse(hallado, res, v$original), n = v$n,
             confianza = ifelse(igual, "alta", "revisar"),
             motivo = ifelse(igual, "Coincide con el catálogo",
                      ifelse(hallado, "Asignado por el catálogo", "No reconocido: sin cambio")),
             row.names = NULL, stringsAsFactors = FALSE)
}

# correcciones: tabla con original y final. Solo coincidencias exactas.
aplicar_correcciones <- function(x, correcciones) {
  if (is.null(correcciones) || nrow(correcciones) == 0) return(x)
  if (anyDuplicated(correcciones$original)) stop("Hay respuestas con más de una corrección.", call. = FALSE)
  txt <- as.character(x)
  i <- match(txt, correcciones$original)
  cambia <- !is.na(i)
  txt[cambia] <- as.character(correcciones$final)[i[cambia]]
  txt[!is.na(txt) & trimws(txt) == ""] <- NA
  txt
}
