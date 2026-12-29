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
#   grupos        opcional: cuando cada ítem tiene sus propias alternativas. Lista de
#                 list(items = posiciones, alternativas, codigos). En ese caso no hay
#                 alternativas generales y codigos es el rango completo (1:5)
#   pendiente     opcional: mensaje que impide codificar hasta que el usuario decida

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
detectar_alternativas <- function(df, items, uniones = NULL, ordenes = ORDENES_CONOCIDOS) {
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
    peso <- vapply(ordenes, function(o) sum(tab$n[tab$clave %in% o]) / sum(tab$n), numeric(1))
    comunes <- vapply(ordenes, function(o) sum(tab$clave %in% o), integer(1))
    if (max(peso) >= .9 && any(comunes[peso == max(peso)] > 1)) {
      cand <- ordenes[peso == max(peso)]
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

# --- Escalas en las que cada ítem tiene sus propias alternativas ---
# Por ejemplo, "Muy mal ... Muy bien" en un ítem y "Ninguno ... Muchos" en otro

ORDENES_POR_ITEM <- c(ORDENES_CONOCIDOS, list(
  c("muy mal", "mal", "regular", "bien", "muy bien"),
  c("muy mala", "mala", "regular", "buena", "muy buena"),
  c("muy mala", "mala", "termino medio", "buena", "muy buena"),
  c("mucho peor", "peor", "igual", "mejor", "mucho mejor"),
  c("nada", "poco", "algo", "bastante", "mucho"),
  c("nada", "poco", "algo", "mucho", "muchisimo"),
  c("nada", "poco", "algo", "bastante", "muchisimo"),
  c("nada", "muy poco", "algo", "bastante", "mucho"),
  c("muy poco", "poco", "regular", "mucho", "muchisimo"),
  c("nada satisfecho", "poco satisfecho", "algo satisfecho", "bastante satisfecho", "muy satisfecho"),
  c("ninguno", "pocos", "algunos", "bastantes", "muchos"),
  c("muy pocos", "pocos", "algunos", "muchos", "muchisimos"),
  c("ninguna", "pocas", "algunas", "bastantes", "muchas"),
  c("muy pocas", "pocas", "algunas", "muchas", "muchisimas")))

claves_item <- function(x) unique(stats::na.omit(normalizar_texto(x[!es_vacio(x)])))

# ¿Los ítems casi no comparten respuestas? Es una sospecha: el usuario confirma.
parece_por_item <- function(df, items) {
  if (length(items) < 2) return(FALSE)
  k <- lapply(df[items], claves_item); todas <- unique(unlist(k)); mayor <- max(lengths(k))
  if (mayor < 2) return(FALSE)
  num <- numero_alternativa(todas); muchas <- length(todas) >= 1.5 * mayor && length(todas) - mayor >= 2
  if (length(todas) && !anyNA(num)) {
    # "5. Muchísimo" y "5. Totalmente": el mismo número con textos distintos
    if (!anyDuplicated(num)) return(FALSE)
    return(muchas || nrow(sugerir_uniones(df, items)) == 0)
  }
  muchas
}

# Junta los ítems que usan las mismas respuestas, para ordenarlas una sola vez. Un ítem
# en el que alguien no marcó alguna opción se une al que las tiene todas, si es uno solo.
agrupar_items <- function(df, items) {
  k <- lapply(df[items], claves_item); firma <- vapply(k, function(v) paste(sort(v), collapse = "\r"), "")
  conj <- k[!duplicated(firma)]; u <- unique(firma); destino <- seq_along(u)
  for (i in seq_along(u)) {
    if (length(conj[[i]]) < 3) next
    m <- which(vapply(conj, function(v) length(v) > length(conj[[i]]) && all(conj[[i]] %in% v), logical(1)))
    maximos <- m[!vapply(m, function(j) any(vapply(m, function(h) length(conj[[h]]) > length(conj[[j]]) && all(conj[[j]] %in% conj[[h]]), logical(1))), logical(1))]
    if (length(maximos) == 1) destino[i] <- maximos
  }
  g <- destino[match(firma, u)]
  unname(split(items, factor(g, unique(g))))
}

# Propuesta de orden para un grupo de ítems. Con numerado = TRUE se usa el número escrito.
proponer_grupo <- function(df, items, numerado = FALSE) {
  a <- detectar_alternativas(df, items, ordenes = ORDENES_POR_ITEM); r <- a$tabla$respuesta
  if (numerado) {
    n <- numero_alternativa(normalizar_texto(r)); r <- r[!is.na(n)]; n <- n[!is.na(n)]
    # Dos textos con el mismo número en una misma pregunta: hay que mirarlo
    return(list(items = items, alternativas = r[order(n)], faltantes = character(), reconocido = TRUE, confirmado = length(r) > 0 && !anyDuplicated(n)))
  }
  list(items = items, alternativas = r, completas = a$completas, faltantes = a$faltantes, reconocido = a$reconocido, confirmado = FALSE)
}

# ¿Casi todas las respuestas traen su número? ("4. Bastante")
respuestas_numeradas <- function(df, items) {
  x <- normalizar_texto(unlist(lapply(df[items], as.character), use.names = FALSE)); x <- x[!is.na(x) & !es_vacio(x)]
  length(x) > 0 && mean(!is.na(numero_alternativa(x))) >= .9
}

# Alternativas y códigos que corresponden a un ítem (posición) de la escala
alternativas_de <- function(esc, i) {
  if (is.null(esc$grupos)) return(esc[c("alternativas", "codigos")])
  g <- Find(function(z) i %in% z$items, esc$grupos)
  g[c("alternativas", "codigos")]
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
    if (length(e$inversos) && !all(e$inversos %in% seq_along(e$items)))
      add("Escala ", n, ": un ítem inverso no existe en la escala.")
    if (length(e$pendiente)) { add("Escala ", n, ": ", e$pendiente); next }
    if (!is.null(e$grupos)) {
      en <- unlist(lapply(e$grupos, `[[`, "items"))
      if (!setequal(en, seq_along(e$items)) || anyDuplicated(en)) add("Escala ", n, ": hay ítems sin alternativas o con dos listas.")
      for (g in e$grupos) {
        q <- paste0("Escala ", n, ", ", paste0(e$prefijo, g$items, collapse = ", "), ": ")
        if (length(g$alternativas) < 2) add(q, "necesita al menos dos alternativas.")
        if (length(g$codigos) != length(g$alternativas) || !is.numeric(g$codigos) || anyNA(g$codigos)) add(q, "cada alternativa necesita un código numérico.")
        else if (!all(g$codigos >= min(e$codigos) & g$codigos <= max(e$codigos))) add(q, "hay un código fuera del rango de la escala.")
        if (anyDuplicated(normalizar_texto(g$alternativas))) add(q, "hay alternativas repetidas.")
      }
      next
    }
    if (length(e$alternativas) < 2) add("Escala ", n, ": necesita al menos dos alternativas.")
    if (length(e$codigos) != length(e$alternativas) || !is.numeric(e$codigos) || anyNA(e$codigos))
      add("Escala ", n, ": cada alternativa necesita un código numérico.")
    else if (anyDuplicated(e$codigos)) {
      d <- e$codigos == e$codigos[duplicated(e$codigos)][1]
      add("Escala ", n, ": estas alternativas tienen el mismo número: ", paste0("\"", e$alternativas[d], "\"", collapse = ", "), ". Si son la misma, únelas. Si son de preguntas distintas, elige \"Cada ítem tiene sus propias alternativas\".")
    }
    if (any(es_vacio(e$alternativas))) add("Escala ", n, ": hay una alternativa vacía.")
    if (anyDuplicated(normalizar_texto(e$alternativas))) add("Escala ", n, ": hay alternativas repetidas.")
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
  no_reconocidas <- data.frame()
  nombres <- nombres_items(esc)
  for (i in seq_along(nombres)) {
    it <- nombres[i]; a <- alternativas_de(esc, i)
    x <- as.character(df[[it]])
    k <- normalizar_texto(aplicar_uniones(x, esc$uniones))
    cod <- a$codigos[match(k, normalizar_texto(a$alternativas))]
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
