# ============================================================================
# GUARDAR Y RETOMAR EL AVANCE
# ============================================================================
# El archivo .json guarda las decisiones, no la base de datos. Sí incluye los
# títulos de las preguntas y las respuestas abiertas que se corrigieron.
# Abrirlo no ejecuta código.

CAMPOS_AVANCE <- c("cols", "edad", "corr", "excl", "escalas", "puntajes", "orden", "como_cat", "calidad", "visitados")

avance_a_json <- function(estado, archivo) {
  estado$puntajes <- unname(estado$puntajes)
  x <- c(list(formato = "psiclean", version = 1), stats::setNames(lapply(CAMPOS_AVANCE, function(k) estado[[k]]), CAMPOS_AVANCE))
  jsonlite::write_json(x, archivo, dataframe = "columns", null = "null", na = "null", digits = NA, pretty = TRUE)
}

# Devuelve el estado listo para usar o se detiene con un mensaje claro
avance_desde_json <- function(archivo, df) {
  malo <- function() stop("Este archivo no es un avance guardado de PsyClean.", call. = FALSE)
  x <- tryCatch(jsonlite::read_json(archivo, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE), error = function(e) malo())
  if (!is.list(x) || !identical(x$formato, "psiclean") || is.null(x$cols$original)) malo()
  txt <- function(v) as.character(unlist(v))
  num1 <- function(v) { v <- suppressWarnings(as.numeric(unlist(v))); if (length(v) == 1 && !is.na(v)) v }
  co <- tryCatch(data.frame(original = txt(x$cols$original), nuevo = txt(x$cols$nuevo), tipo = txt(x$cols$tipo), stringsAsFactors = FALSE), error = function(e) malo())
  if (!setequal(co$original, names(df)) || nrow(co) != ncol(df)) {
    f <- setdiff(co$original, names(df)); s <- setdiff(names(df), co$original)
    stop("Este avance es de otro formulario. ", if (length(f)) paste0("Falta la pregunta \u201c", f[1], "\u201d. ") else if (length(s)) paste0("El archivo tiene una pregunta nueva: \u201c", s[1], "\u201d. "),
         "Sube el Excel con el que lo guardaste o uno con las mismas preguntas.", call. = FALSE)
  }
  if (!all(co$tipo %in% TIPOS_COLUMNA)) malo()
  co <- co[match(names(df), co$original), ]; rownames(co) <- NULL
  co$bloque <- sugerir_clasificacion(df)$bloque
  existe <- function(v) all(v %in% names(df))
  tryCatch({
    corr <- data.frame(col = txt(x$corr$col), original = txt(x$corr$original), final = txt(x$corr$final), stringsAsFactors = FALSE)
    corr <- corr[corr$col %in% names(df), ]
    excl <- lapply(x$excl, function(e) {
      e$variable <- txt(e$variable); if (!existe(e$variable) || !e$tipo %in% c("rango", "categoria", "vacio", "duplicado")) malo()
      if (!is.null(e$valores)) e$valores <- txt(e$valores)
      Filter(Negate(is.null), e)
    })
    escalas <- lapply(x$escalas, function(e) {
      if (!existe(txt(e$items))) malo()
      r <- list(id = clave_escala(), nombre = txt(e$nombre)[1], prefijo = txt(e$prefijo)[1], items = txt(e$items), inversos = intersect(txt(e$inversos), txt(e$items)),
           alternativas = txt(e$alternativas), completas = txt(e$completas), faltantes = txt(e$faltantes), sueltas = txt(e$sueltas),
           uniones = if (length(txt(e$uniones$original))) data.frame(original = txt(e$uniones$original), final = txt(e$uniones$final), stringsAsFactors = FALSE),
           distintas = txt(e$distintas), reconocido = isTRUE(e$reconocido), confirmado = isTRUE(e$confirmado), inicio = if (txt(e$inicio)[1] %in% c("0", "1", "original")) txt(e$inicio)[1] else "1")
      if (isTRUE(e$por_item)) {
        r$por_item <- TRUE; r$n_opciones <- num1(e$n_opciones)
        g <- lapply(e$grupos, function(z) list(items = txt(z$items), alternativas = txt(z$alternativas), completas = txt(z$completas), faltantes = txt(z$faltantes),
                                               reconocido = isTRUE(z$reconocido), confirmado = isTRUE(z$confirmado)))
        en <- unlist(lapply(g, `[[`, "items"))
        if (setequal(en, r$items) && !anyDuplicated(en) && !is.null(r$n_opciones)) { r$grupos <- unname(g); r <- revisar_por_item(r) } else r <- preparar_por_item(df, r)
      } else {
        # Los avances anteriores a esta opción no traen la sospecha: se revisa al abrirlos
        if (isTRUE(e$misma)) r$misma <- TRUE
        r$sospecha <- if (is.null(e$sospecha)) is.null(r$misma) && !NROW(r$uniones) && parece_por_item(df, r$items) else isTRUE(e$sospecha)
        if (r$sospecha) r$confirmado <- FALSE
      }
      r
    })
    puntajes <- lapply(x$puntajes, function(s) c(list(nombre = txt(s$nombre)[1], items = intersect(txt(s$items), names(df)),
      metodo = if (identical(txt(s$metodo), "promedio")) "promedio" else "suma", max_vacios = num1(s$max_vacios) %||% 0), if (identical(txt(s$si_falta), "excluir")) list(si_falta = "excluir")))
    q <- x$calidad
    list(cols = co, edad = if (length(txt(x$edad)) == 1 && existe(txt(x$edad))) txt(x$edad), corr = corr, excl = unname(excl), escalas = unname(escalas), puntajes = unname(puntajes),
         orden = lapply(x$orden[names(x$orden) %in% names(df)], txt),
         como_cat = intersect(txt(x$como_cat), names(df)),
         calidad = list(invariables = isTRUE(q$invariables), n = num1(q$n), mahalanobis = isTRUE(q$mahalanobis), p = num1(q$p) %||% .001,
                        cons_inv = txt(q$cons_inv), cons_ati = txt(q$cons_ati)),
         visitados = intersect(as.integer(unlist(x$visitados)), 1:8))
  }, error = function(e) malo())
}
