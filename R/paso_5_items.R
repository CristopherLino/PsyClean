# ============================================================================
# PASO 5: ESCALAS EN LAS QUE CADA ÍTEM TIENE SUS PROPIAS ALTERNATIVAS
# ============================================================================
# e$por_item    TRUE si el usuario indicó que cada ítem tiene las suyas
# e$grupos      ítems que comparten respuestas: items (texto original), alternativas, confirmado...
# e$n_opciones  cuántas alternativas tenía cada pregunta en el cuestionario
# Si las respuestas traen su número ("4. Bastante"), se usa ese y no hay que ordenar.

es_numerada <- function(e) identical(e$inicio, "original")

preparar_por_item <- function(df, e) {
  num <- respuestas_numeradas(df, e$items); previos <- e$grupos
  e$grupos <- lapply(agrupar_items(df, e$items), function(it) Find(function(g) identical(g$items, it), previos) %||% proponer_grupo(df, it, num))
  e$por_item <- TRUE; e$sospecha <- FALSE; e$uniones <- NULL; e$distintas <- character()
  e$alternativas <- character(); e$completas <- character(); e$faltantes <- character(); e$sueltas <- character(); e$reconocido <- FALSE
  e$inicio <- if (num) "original" else if (isTRUE(e$inicio %in% c("0", "1"))) e$inicio else "1"
  if (is.null(e$n_opciones)) e$n_opciones <- max(2, lengths(lapply(e$grupos, `[[`, "alternativas")))
  revisar_por_item(e)
}

# Un grupo está listo si el usuario lo confirmó y tiene todas las alternativas
grupo_listo <- function(e, g) isTRUE(g$confirmado) && length(g$alternativas) >= 2 && (es_numerada(e) || length(g$alternativas) == e$n_opciones)
revisar_por_item <- function(e) { e$confirmado <- all(vapply(e$grupos, function(g) grupo_listo(e, g), logical(1))); e }

codigos_grupo <- function(e, g) {
  if (es_numerada(e)) numero_alternativa(normalizar_texto(g$alternativas)) else as.numeric(e$inicio) + seq_along(g$alternativas) - 1
}

# Parte de la escala que recibe el motor. it = ítems vigentes
grupos_a_motor <- function(e, it) {
  g <- lapply(e$grupos, function(g) list(items = as.integer(stats::na.omit(match(g$items, it))), alternativas = g$alternativas, codigos = codigos_grupo(e, g), listo = grupo_listo(e, g)))
  g <- Filter(function(z) length(z$items) > 0, g)
  faltan <- unlist(lapply(Filter(function(z) !z$listo, g), `[[`, "items"))
  todos <- as.numeric(unlist(lapply(g, `[[`, "codigos")))
  rango <- if (!es_numerada(e)) as.numeric(e$inicio) + seq_len(e$n_opciones) - 1 else if (length(todos) && all(todos == floor(todos))) seq(min(todos), max(todos)) else sort(unique(todos))
  c(list(codigos = as.numeric(rango), grupos = lapply(g, function(z) z[c("items", "alternativas", "codigos")])),
    if (length(faltan)) list(pendiente = paste0("falta confirmar las alternativas de ", paste0(e$prefijo, sort(faltan), collapse = ", "), ".")))
}

# "1. Nada", "a) Nada" o "- Nada", una por línea -> "Nada"
leer_pegadas <- function(texto) {
  x <- trimws(strsplit(texto %||% "", "[\r\n]+")[[1]])
  x <- trimws(sub("^([0-9]{1,2}|[A-Za-z])\\s*[=.):-]+\\s*(?=\\S)|^[-*\u2022]\\s*", "", x, perl = TRUE))
  x <- x[!es_vacio(x)]
  x[!duplicated(normalizar_texto(x))]
}

# Aplica una acción de la pantalla a un grupo. Devuelve list(e, aviso, error)
editar_grupo <- function(df, e, x) {
  k <- x$g; g <- e$grupos[[k]]; a <- g$alternativas; aviso <- NULL; fallo <- function(t) list(e = e, error = t)
  if (x$op == "confirmar") {
    if (length(a) < 2 || (!es_numerada(e) && length(a) != e$n_opciones)) return(fallo(paste0("Este ítem debe tener ", e$n_opciones, " alternativas.")))
    g$confirmado <- TRUE
  } else if (x$op == "separar") {
    nuevos <- lapply(g$items, function(i) { z <- g; z$items <- i; z$confirmado <- es_numerada(e) && g$confirmado; z })
    e$grupos <- append(e$grupos[-k], nuevos, k - 1)
    return(list(e = revisar_por_item(e)))
  } else {
    if (x$op == "mover") {
      j <- x$i + x$d; if (j < 1 || j > length(a)) return(list(e = e)); a[c(x$i, j)] <- a[c(j, x$i)]
    } else if (x$op == "quitar") {
      if (length(a) <= 2) return(fallo("Se necesitan al menos dos alternativas.")); a <- a[-x$i]
    } else if (x$op == "agregar") {
      n <- trimws(x$texto %||% ""); if (!nzchar(n)) return(fallo("Escribe la alternativa."))
      if (normalizar_texto(n) %in% normalizar_texto(a)) return(fallo("Esa alternativa ya está en la lista."))
      num <- numero_alternativa(normalizar_texto(n))
      if (es_numerada(e)) {
        if (is.na(num)) return(fallo("Escribe también su número, como en tu formulario. Por ejemplo: 1. Nada."))
        if (num %in% codigos_grupo(e, g)) return(fallo(paste0("Este ítem ya tiene una alternativa con el número ", format_num(num), ".")))
      }
      a <- c(a, n); if (es_numerada(e)) a <- a[order(numero_alternativa(normalizar_texto(a)))] else aviso <- "Se agregó al final. Usa las flechas para ubicarla."
    } else if (x$op == "completar") {
      a <- if (all(normalizar_texto(a) %in% normalizar_texto(g$completas))) g$completas else c(a, g$faltantes[!normalizar_texto(g$faltantes) %in% normalizar_texto(a)])
    } else if (x$op == "pegar") {
      p <- leer_pegadas(x$texto); if (length(p) < 2) return(fallo("Pega al menos dos alternativas, una en cada línea."))
      obs <- detectar_alternativas(df, g$items)$tabla$respuesta; sobran <- obs[!normalizar_texto(obs) %in% normalizar_texto(p)]
      a <- c(p, sobran)
      aviso <- if (length(sobran)) paste0("Hay respuestas que no están en lo que pegaste: ", paste(sobran, collapse = ", "), ". Quedaron al final.") else "Alternativas agregadas. Revisa y confirma."
    }
    # En las numeradas el orden no depende del usuario: basta que no se repita el número
    g$confirmado <- es_numerada(e) && !anyDuplicated(numero_alternativa(normalizar_texto(a)))
    g$alternativas <- a
  }
  e$grupos[[k]] <- g
  list(e = revisar_por_item(e), aviso = aviso)
}

# --- Pantalla ---
sospecha_ui <- function() aviso_ui("warning",
  p(class = "mb-1", strong("Parece que cada ítem tiene sus propias alternativas.")),
  p(class = "mb-2", "Las preguntas de esta escala casi no comparten respuestas. Por ejemplo, una va de \u201cMuy mal\u201d a \u201cMuy bien\u201d y otra de \u201cNinguno\u201d a \u201cMuchos\u201d. ¿Es así en tu cuestionario?"),
  accion("cod_por_item", list(si = TRUE), "Sí, cada ítem tiene las suyas", class = "btn btn-sm btn-primary me-1 mb-1"),
  accion("cod_por_item", list(si = FALSE), "No, todos usan las mismas", class = "btn btn-sm btn-outline-primary mb-1"))

# Envía lo escrito en un campo: accion_texto("pegar", 2, "campo", "Usar")
accion_texto <- function(op, k, campo, texto, class = "btn btn-sm btn-outline-primary") tags$button(type = "button", class = class,
  onclick = sprintf("psi('cod_grupo',{op:'%s',g:%d,texto:document.getElementById('%s').value})", op, k, campo), texto)

grupo_ui <- function(e, k, it) {
  g <- e$grupos[[k]]; a <- g$alternativas; n <- length(a); cod <- codigos_grupo(e, g); num <- es_numerada(e); listo <- grupo_listo(e, g)
  pos <- match(g$items, it); pos <- pos[!is.na(pos)]; if (!length(pos)) return(NULL)
  nom <- paste0(e$prefijo, pos, collapse = ", "); op <- function(o, ...) c(list(op = o, g = k), list(...))
  titulo <- tagList(lapply(utils::head(pos, 4), function(p) div(class = "grupo-item", rotulo_item(e, it)[p])), if (length(pos) > 4) div(class = "small text-secondary", paste("y", cuantos(length(pos) - 4, "ítem más", "ítems más"))))
  if (listo) return(div(class = "grupo listo", titulo,
    div(class = "resumen", lapply(seq_len(n), function(i) span(span(class = "codigo", format_num(cod[i])), " ", if (num) sub("^\\s*-?[0-9]+([.,][0-9]+)?\\s*[=.):-]\\s*", "", a[i]) else a[i]))),
    accion("cod_grupo", op("cambiar"), "Cambiar", class = "btn btn-link btn-sm p-0", titulo = paste("Cambiar alternativas de", nom))))
  falt <- g$faltantes[!normalizar_texto(g$faltantes) %in% normalizar_texto(a)]; dif <- e$n_opciones - n; f <- function(x) paste0("grp_", x, "_", e$id, "_", k)
  div(class = "grupo", titulo,
    if (length(pos) > 1) div(class = "small text-secondary", "Estos ítems tienen las mismas respuestas. ", accion("cod_grupo", op("separar"), "Ordenarlos por separado", class = "btn btn-link btn-sm p-0 align-baseline")),
    tags$table(class = "tabla-ed angosta", tags$tbody(lapply(seq_len(n), function(i) tags$tr(tags$td(span(class = "codigo", format_num(cod[i]))), tags$td(a[i]),
      tags$td(class = "text-end text-nowrap",
        if (!num) tagList(accion("cod_grupo", op("mover", i = i, d = -1), "\u2191", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Subir", a[i], "en", nom), disabled = i == 1),
          accion("cod_grupo", op("mover", i = i, d = 1), "\u2193", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Bajar", a[i], "en", nom), disabled = i == n)),
        accion("cod_grupo", op("quitar", i = i), "\u00d7", titulo = paste("Quitar", a[i], "de", nom))))))),
    if (length(falt)) div(class = "nota-grupo", "Nadie marcó ", strong(paste(falt, collapse = ", "), .noWS = "after"), ". Si está en tu cuestionario, agrégala. ", accion("cod_grupo", op("completar"), "Agregar"))
    else if (!num && dif > 0) div(class = "nota-grupo", cuantos(dif, "alternativa no fue marcada por nadie.", "alternativas no fueron marcadas por nadie."), " Agrégala según tu cuestionario: si falta, los números quedarán corridos."),
    if (!num && dif < 0) div(class = "nota-grupo", paste0("Hay ", n, " respuestas y tu cuestionario tenía ", e$n_opciones, ". Quita con \u00d7 la que no corresponde: esa respuesta quedará vacía.")),
    if (num && anyDuplicated(cod)) div(class = "nota-grupo", "Dos respuestas distintas tienen el mismo número en esta pregunta. Si significan lo mismo, confirma. Si no, corrige el Excel."),
    if (num && n < 2) div(class = "nota-grupo", "Agrega las alternativas de esta pregunta con su número."),
    tags$details(class = "my-2", tags$summary(if (num) "Agregar una alternativa" else "Agregar o pegar desde el cuestionario"),
      div(class = "d-flex gap-2 mt-2", tags$input(type = "text", id = f("nueva"), class = "form-control", `aria-label` = paste("Otra alternativa para", nom), placeholder = if (num) "1. Nada" else "Otra alternativa"), accion_texto("agregar", k, f("nueva"), "Agregar")),
      if (!num) div(class = "mt-2", tags$label(class = "small", `for` = f("pegar"), "Pega todas, de menor a mayor, una en cada línea"), tags$textarea(id = f("pegar"), class = "form-control mb-2", rows = 5), accion_texto("pegar", k, f("pegar"), "Usar estas"))),
    accion("cod_grupo", op("confirmar"), "El orden es correcto", class = "btn btn-sm btn-primary", disabled = n < 2 || (!num && dif != 0), titulo = paste("Confirmar el orden de", nom)))
}

por_item_ui <- function(e, it) {
  g <- Filter(function(z) any(z$items %in% it), e$grupos); listos <- sum(vapply(g, function(z) grupo_listo(e, z), logical(1))); num <- es_numerada(e)
  r <- range(c(unlist(lapply(e$grupos, function(z) codigos_grupo(e, z)))), na.rm = TRUE)
  tagList(
    if (num) aviso_ui("info", "Usamos el número que ya trae cada respuesta: de ", strong(paste(format_num(r[1]), "a", format_num(r[2])), .noWS = "after"),
                      ". Si tu cuestionario tenía un número menor o mayor que nadie marcó, agrégalo con \u201cCambiar\u201d en cualquier ítem.")
    else tagList(
      selectInput("cod_opciones", "¿Cuántas alternativas tenía cada pregunta en tu cuestionario?", 2:11, e$n_opciones, selectize = FALSE),
      radioButtons("cod_inicio", "Los números empiezan en", inline = TRUE, selected = e$inicio, choices = c("0", "1")),
      p(class = "text-secondary", "Ordena cada lista de menor a mayor, tal como está en el cuestionario. Si un ítem es inverso, no cambies su orden: márcalo como inverso."),
      p(class = "mb-2", strong(paste(listos, "de", length(g))), if (length(g) == 1) " lista confirmada" else " listas confirmadas")),
    lapply(seq_along(e$grupos), function(k) grupo_ui(e, k, it)),
    accion("cod_por_item", list(si = FALSE), "Todos los ítems usan las mismas alternativas", class = "btn btn-link btn-sm p-0 mt-3"))
}
