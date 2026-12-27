# ============================================================================
# PsyClean 3.0 - ESCALAS: ALTERNATIVAS, CODIFICACIÓN E ÍTEMS INVERSOS
# ============================================================================
# Cada escala es una lista:
#   nombre        "Compromiso académico"
#   prefijo       "UWES"  -> los ítems se llaman UWES1, UWES2, ...
#   items         textos originales de las preguntas, en orden
#   alternativas  respuestas en orden ascendente
#   codigos       número de cada alternativa (0:6, 1:5, ...)
#   inversos      posiciones de los ítems inversos (c(3, 7)); vacío si no hay
#   uniones       opcional: data.frame(original, final) con alternativas que son la
#                 misma, mal escritas en algún ítem ("Rasas veces" -> "Raras veces")

ORDENES_CONOCIDOS <- list(
  c("nunca", "casi nunca", "a veces", "casi siempre", "siempre"),
  c("nunca", "casi nunca", "algunas veces", "casi siempre", "siempre"),
  c("nunca", "casi nunca", "algunas veces", "regularmente", "bastantes veces", "casi siempre", "siempre"),
  c("nunca", "algunas veces", "bastantes veces", "siempre"),
  c("nunca", "rara vez", "a veces", "a menudo", "siempre"),
  c("nunca", "raramente", "ocasionalmente", "frecuentemente", "siempre"),
  c("nunca", "rara vez", "algunas veces", "frecuentemente", "siempre"),
  c("nunca", "raras veces", "algunas veces", "muchas veces", "siempre"),
  c("nunca", "muy pocas veces", "algunas veces", "muchas veces", "siempre"),
  c("raras veces", "pocas veces", "algunas veces", "con frecuencia", "siempre"),
  c("nunca", "varios dias", "mas de la mitad de los dias", "casi todos los dias"),
  c("para nada", "varios dias", "mas de la mitad de los dias", "casi todos los dias"),
  c("totalmente en desacuerdo", "en desacuerdo", "ni de acuerdo ni en desacuerdo", "de acuerdo", "totalmente de acuerdo"),
  c("totalmente en desacuerdo", "en desacuerdo", "de acuerdo", "totalmente de acuerdo"),
  c("muy en desacuerdo", "en desacuerdo", "de acuerdo", "muy de acuerdo"),
  c("muy en desacuerdo", "en desacuerdo", "ni de acuerdo ni en desacuerdo", "de acuerdo", "muy de acuerdo"),
  c("totalmente en desacuerdo", "en desacuerdo", "neutral", "de acuerdo", "totalmente de acuerdo"),
  c("totalmente en desacuerdo", "en desacuerdo", "algo en desacuerdo", "algo de acuerdo", "de acuerdo", "totalmente de acuerdo"),
  c("nada", "poco", "regular", "bastante", "mucho"),
  c("nada", "un poco", "bastante", "mucho"),
  c("muy malo", "malo", "regular", "bueno", "muy bueno"),
  c("muy insatisfecho", "insatisfecho", "ni satisfecho ni insatisfecho", "satisfecho", "muy satisfecho"),
  c("no", "a veces", "si"),
  c("no", "si"),
  c("falso", "verdadero")
)

# Respuestas que aparecen en los ítems y propuesta de orden.
# reconocido = FALSE -> el usuario debe ordenarlas.
# faltantes = alternativas de una escala conocida que nadie marcó: si no se
# agregan, todos los códigos quedarían desplazados.
# sueltas = respuestas que no encajan en la escala conocida; van al final.
# completas = las detectadas y las faltantes, ya en orden.
detectar_alternativas <- function(df, items, uniones = NULL) {
  todo <- aplicar_uniones(unlist(lapply(df[items], as.character), use.names = FALSE), uniones)
  todo <- todo[!es_vacio(todo)]
  if (length(todo) == 0) return(list(tabla = data.frame(respuesta = character(), n = integer()), reconocido = FALSE, faltantes = character(), completas = character()))
  v <- conteo_valores(todo)
  k <- normalizar_texto(v$original); k[is.na(k)] <- v$original[is.na(k)]
  tab <- data.frame(respuesta = trimws(v$original[!duplicated(k)]), clave = unique(k), stringsAsFactors = FALSE)
  tab$n <- as.integer(tapply(v$n, factor(k, levels = tab$clave), sum))

  num <- numero_alternativa(tab$clave)
  faltantes <- character(); reconocido <- FALSE; completas <- NULL; sueltas <- character()
  if (all(!is.na(num)) && !anyDuplicated(num)) {
    tab <- tab[order(num), ]; reconocido <- TRUE
    if (all(num == floor(num))) {
      # Solo huecos intermedios: los extremos no se pueden deducir
      huecos <- setdiff(seq(min(num), max(num)), num)
      if (length(huecos) > 0 && length(huecos) <= 11) {
        faltantes <- as.character(huecos)
        completas <- c(tab$respuesta, faltantes)[order(c(sort(num), huecos))]
      }
    }
  } else {
    # Se elige la escala conocida que cubre más respuestas y, si empatan, la más
    # corta. Hasta un 10 % puede no encajar (p. ej. alguien escribió "tal vez").
    peso <- vapply(ORDENES_CONOCIDOS, function(o) sum(tab$n[tab$clave %in% o]) / sum(tab$n), numeric(1))
    comunes <- vapply(ORDENES_CONOCIDOS, function(o) sum(tab$clave %in% o), integer(1))
    if (max(peso) >= .9 && any(comunes[peso == max(peso)] > 1)) {
      cand <- ORDENES_CONOCIDOS[peso == max(peso)]
      o <- cand[[which.min(lengths(cand))]]
      sueltas <- tab$respuesta[!tab$clave %in% o]
      tab <- tab[match(c(intersect(o, tab$clave), setdiff(tab$clave, o)), tab$clave), ]
      faltantes <- setdiff(o, tab$clave)
      mayus <- function(z) paste0(toupper(substr(z, 1, 1)), substring(z, 2))
      completas <- c(ifelse(o %in% tab$clave, tab$respuesta[match(o, tab$clave)], mayus(o)), sueltas)
      faltantes <- mayus(faltantes)
      reconocido <- !length(sueltas)
    }
  }
  rownames(tab) <- NULL
  list(tabla = tab[c("respuesta", "n")], reconocido = reconocido, faltantes = faltantes,
       completas = completas %||% tab$respuesta, sueltas = sueltas)
}

# Reemplaza cada alternativa unida por la definitiva, sin distinguir tildes ni mayúsculas
aplicar_uniones <- function(x, uniones) {
  if (NROW(uniones) == 0) return(x)
  i <- match(normalizar_texto(x), normalizar_texto(uniones$original)); i[es_vacio(x)] <- NA
  x[!is.na(i)] <- as.character(uniones$final)[i[!is.na(i)]]
  x
}

# "De acuerdo" / "desacuerdo", "satisfecho" / "insatisfecho": se escriben casi igual
# pero significan lo contrario
son_opuestas <- function(a, b) {
  if (xor(grepl("desacuerdo", a), grepl("desacuerdo", b))) return(TRUE)
  pa <- strsplit(a, "[^a-z0-9]+")[[1]]; pb <- strsplit(b, "[^a-z0-9]+")[[1]]
  da <- setdiff(pa, pb); db <- setdiff(pb, pa); neg <- c("no", "sin", "ni", "nada")
  if (any(da %in% neg) != any(db %in% neg)) return(TRUE)
  pre <- function(u, v) any(u %in% outer(c("des", "dis", "in", "im", "ir", "i"), v, paste0))
  length(da) > 0 && length(db) > 0 && (pre(da, db) || pre(db, da))
}

# Alternativas que podrían ser la misma con un error de digitación: se escriben casi
# igual y nunca aparecen juntas en un mismo ítem. Es una propuesta: el usuario confirma.
sugerir_uniones <- function(df, items, uniones = NULL) {
  nada <- data.frame(original = character(), final = character(), n = integer(), items = character(), stringsAsFactors = FALSE)
  por_item <- lapply(df[items], function(x) { x <- aplicar_uniones(as.character(x), uniones); x[!es_vacio(x)] })
  v <- conteo_valores(unlist(por_item, use.names = FALSE)); if (nrow(v) < 2) return(nada)
  clave <- normalizar_texto(v$original); n <- tapply(v$n, factor(clave, unique(clave)), sum); k <- names(n)
  if (length(k) < 2 || length(k) > 30) return(nada)
  texto <- trimws(v$original[match(k, clave)])
  esta <- vapply(por_item, function(x) k %in% normalizar_texto(x), logical(length(k)))   # alternativa x ítem
  esta <- matrix(esta, nrow = length(k))
  num <- numero_alternativa(k); conocidas <- k %in% unlist(ORDENES_CONOCIDOS); salida <- nada
  for (i in seq_len(length(k) - 1)) for (j in (i + 1):length(k)) {
    if (any(esta[i, ] & esta[j, ])) next
    if (!is.na(num[i]) && !is.na(num[j]) && num[i] != num[j]) next
    d <- stringdist::stringdist(k[i], k[j], method = "osa"); largo <- max(nchar(k[c(i, j)]))
    if (min(nchar(k[c(i, j)])) < 4 || d > 2 || d / largo > .2 || son_opuestas(k[i], k[j])) next
    # Se propone conservar la que existe en escalas conocidas; si no, la más usada
    f <- if (conocidas[i] != conocidas[j]) c(i, j)[conocidas[c(i, j)]] else i
    o <- setdiff(c(i, j), f)
    salida <- rbind(salida, data.frame(original = texto[o], final = texto[f], n = as.integer(n[o]), items = paste(which(esta[o, ]), collapse = ", "), stringsAsFactors = FALSE))
  }
  salida[!duplicated(salida$original) & !salida$original %in% salida$final, ]
}

# "3", "3 = A veces", "3. A veces", "A veces (3)" -> 3
numero_alternativa <- function(clave) {
  a <- sub("^(-?[0-9]+([.,][0-9]+)?)(\\s*[=.):-].*)?$", "\\1", clave)
  b <- sub("^.*\\(\\s*(-?[0-9]+)\\s*\\)$", "\\1", clave)
  s <- ifelse(a != clave | grepl("^-?[0-9]+([.,][0-9]+)?$", clave), a, b)
  suppressWarnings(as.numeric(gsub(",", ".", s)))
}

nombres_items <- function(esc) paste0(esc$prefijo, seq_along(esc$items))

# Problemas que impiden codificar. Vacío = todo correcto.
validar_escalas <- function(escalas, columnas_formulario, nombres_usados = character()) {
  p <- character(); add <- function(...) p <<- c(p, paste0(...))
  for (e in escalas) {
    n <- e$nombre %||% e$prefijo %||% "sin nombre"
    if (is.null(e$prefijo) || !grepl("^[[:alpha:]][[:alnum:]_.]*$", e$prefijo))
      add("Escala ", n, ": el prefijo debe empezar con una letra y no tener espacios.")
    if (length(e$items) == 0) add("Escala ", n, ": no tiene ítems seleccionados.")
    if (anyDuplicated(e$items)) add("Escala ", n, ": tiene ítems repetidos.")
    f <- setdiff(e$items, columnas_formulario)
    if (length(f)) add("Escala ", n, ": no se encontró la pregunta \"", f[1], "\".")
    if (length(e$alternativas) < 2) add("Escala ", n, ": necesita al menos dos alternativas.")
    if (length(e$codigos) != length(e$alternativas) || !is.numeric(e$codigos) || anyNA(e$codigos))
      add("Escala ", n, ": cada alternativa necesita un código numérico.")
    else if (anyDuplicated(e$codigos)) add("Escala ", n, ": hay códigos repetidos.")
    if (any(es_vacio(e$alternativas))) add("Escala ", n, ": hay una alternativa vacía.")
    if (anyDuplicated(normalizar_texto(e$alternativas))) add("Escala ", n, ": hay alternativas repetidas.")
    if (length(e$inversos) && !all(e$inversos %in% seq_along(e$items)))
      add("Escala ", n, ": un ítem inverso no existe en la escala.")
  }
  prefijos <- unlist(lapply(escalas, `[[`, "prefijo"))
  if (anyDuplicated(prefijos)) add("Hay dos escalas con el mismo prefijo.")
  todos <- unlist(lapply(escalas, `[[`, "items"))
  rep <- unique(todos[duplicated(todos)])
  if (length(rep)) add("Esta pregunta está en más de una escala: \"", rep[1], "\".")
  nuevos <- c(unlist(lapply(escalas, function(e) if (length(e$items)) nombres_items(e))), nombres_usados)
  dup <- unique(nuevos[duplicated(nuevos)])
  if (length(dup)) add("Nombres repetidos: ", paste(dup, collapse = ", "), ". Cambia el prefijo o el nombre de la variable.")
  unique(p)
}

# Convierte texto en códigos (sin invertir). Tolera tildes, mayúsculas y
# espacios. Lo que no coincide queda como NA y se informa.
codificar_escala <- function(df, esc) {
  clave <- normalizar_texto(esc$alternativas)
  no_reconocidas <- data.frame()
  nombres <- nombres_items(esc)
  for (it in nombres) {
    x <- as.character(df[[it]])
    k <- normalizar_texto(aplicar_uniones(x, esc$uniones))
    cod <- esc$codigos[match(k, clave)]
    mal <- !es_vacio(x) & is.na(cod)
    if (any(mal)) {
      t <- conteo_valores(x[mal])
      no_reconocidas <- rbind(no_reconocidas, data.frame(Escala = esc$prefijo, Item = it, Respuesta = t$original,
                                                       Casos = t$n, stringsAsFactors = FALSE))
    }
    df[[it]] <- cod
  }
  list(datos = df, no_reconocidas = no_reconocidas)
}

# Inversión con el mínimo y máximo TEÓRICOS de la escala, no los observados
invertir_codigos <- function(x, codigos) min(codigos) + max(codigos) - x

invertir_items <- function(df, esc) {
  for (i in nombres_items(esc)[esc$inversos]) df[[i]] <- invertir_codigos(df[[i]], esc$codigos)
  df
}
