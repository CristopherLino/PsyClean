# ============================================================================
# PASO 4: ESCALAS  |  PASO 5: CODIFICAR
# ============================================================================
paso4_ui <- function() tagList(
  encabezado(4, "Agrupa las preguntas de cada cuestionario y dales un nombre corto."),
  uiOutput("sugerencia_escalas"),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)), card(card_header(uiOutput("titulo_escala")), card_body(uiOutput("form_escala"))),
                 card(card_header("Escalas guardadas"), card_body(uiOutput("lista_escalas")))))

# Cada escala tiene una clave propia: así sus ítems inversos no se confunden
# con los de otra escala si se elimina una anterior
clave_escala <- local({ k <- 0; function() { k <<- k + 1; paste0("e", k) } })

# Alternativas detectadas y valores iniciales de una escala
completar_escala <- function(df, e) {
  if (isTRUE(e$por_item)) return(preparar_por_item(df, e))
  a <- detectar_alternativas(df, e$items, e$uniones); r <- a$tabla$respuesta; num <- numero_alternativa(normalizar_texto(r))
  e$alternativas <- r; e$confirmado <- a$reconocido && !length(a$faltantes); e$completas <- a$completas; e$faltantes <- a$faltantes; e$sueltas <- a$sueltas
  e$reconocido <- a$reconocido
  e$sospecha <- !isTRUE(e$misma) && !NROW(e$uniones) && parece_por_item(df, e$items); if (e$sospecha) e$confirmado <- FALSE
  e$inicio <- if (length(num) && !anyNA(num)) "original" else "1"
  e
}

paso4_server <- function(input, output, session, app) {
  rv <- app$rv; editando <- reactiveVal(0); forma <- reactiveVal(0)
  observeEvent(rv$version, editando(0))
  items <- reactive({ co <- app$columnas(); co$original[co$tipo == "item"] })
  libres <- reactive({ i <- editando(); setdiff(items(), unlist(lapply(rv$escalas[setdiff(seq_along(rv$escalas), i)], `[[`, "items"))) })

  output$sugerencia_escalas <- renderUI({
    req(rv$crudo); co <- app$columnas(); b <- co$bloque[co$tipo == "item"]
    if (!length(items())) return(aviso_ui("info", "No hay columnas marcadas como ítem. Si tu formulario tiene escalas, márcalas en el paso 2."))
    if (length(rv$escalas) || all(is.na(b))) return(NULL)
    n <- table(b)
    aviso_ui("info", p(class = "mb-2", "Detectamos ", strong(length(n)), if (length(n) == 1) " posible escala, con " else " posibles escalas, con ", paste(n, collapse = ", "), " ítems."),
             actionButton("crear_detectadas", "Crear estas escalas", class = "btn-sm btn-primary"), " Después podrás cambiarles el nombre y los ítems.")
  })
  observeEvent(input$crear_detectadas, {
    co <- app$columnas(); co <- co[co$tipo == "item" & !is.na(co$bloque), ]; b <- unique(co$bloque)
    rv$escalas <- lapply(seq_along(b), function(k) completar_escala(rv$crudo, list(id = clave_escala(), nombre = paste("Escala", k), prefijo = paste0("ESC", k, "_"),
                                                                                 items = co$original[co$bloque == b[k]], inversos = character())))
    editando(1)
  })
  output$titulo_escala <- renderUI(if (editando() > 0) paste("Editar:", rv$escalas[[editando()]]$nombre) else "Nueva escala")
  output$form_escala <- renderUI({
    req(rv$crudo); i <- editando(); forma(); l <- libres()
    e <- if (i > 0) rv$escalas[[i]] else list(nombre = "", prefijo = "", items = character())
    if (!length(l)) return(p(class = "text-secondary", "Todos los ítems ya tienen escala. Para cambiar alguna, usa Editar."))
    pos <- stats::setNames(seq_along(l), corto(l, 60)); hasta <- if (length(e$items)) max(match(e$items, l), na.rm = TRUE) else length(l)
    desde <- if (length(e$items)) min(match(e$items, l), na.rm = TRUE) else 1
    tagList(
      layout_columns(col_widths = c(7, 5), textInput("esc_nombre", "Nombre de la escala", e$nombre, placeholder = "Compromiso académico"),
                     textInput("esc_prefijo", con_ayuda("Prefijo", "Sigla para nombrar los ítems. Con AUT se llamarán AUT1, AUT2, AUT3\u2026"), e$prefijo, placeholder = "UWES")),
      div(class = "rango", selectInput("esc_desde", "Primer ítem", pos, desde, selectize = FALSE),
                     selectInput("esc_hasta", "Último ítem", pos, hasta, selectize = FALSE), div(class = "mb-3", actionButton("esc_rango", "Marcar", class = "btn-outline-primary"))),
      div(class = "lista-items", checkboxGroupInput("esc_items", "Ítems de esta escala", choiceNames = as.list(l), choiceValues = as.list(l), selected = e$items, width = "100%")),
      uiOutput("esc_cuenta"),
      div(actionButton("guardar_escala", "Guardar escala", class = "btn-primary"), if (i > 0) actionButton("nueva_escala", "Crear otra", class = "btn-outline-secondary")))
  })
  output$esc_cuenta <- renderUI(p(strong(length(input$esc_items)), " ítems marcados"))
  observeEvent(input$esc_rango, {
    a <- as.integer(input$esc_desde); b <- as.integer(input$esc_hasta)
    if (a > b) return(avisar("El primer ítem debe estar antes que el último.", "error"))
    updateCheckboxGroupInput(session, "esc_items", selected = libres()[a:b])
  })
  observeEvent(input$nueva_escala, editando(0))
  observeEvent(input$editar_escala, editando(input$editar_escala$i))
  observeEvent(input$guardar_escala, {
    i <- editando(); it <- intersect(items(), input$esc_items); pre <- trimws(input$esc_prefijo); nom <- trimws(input$esc_nombre)
    otros <- vapply(rv$escalas[setdiff(seq_along(rv$escalas), i)], `[[`, "", "prefijo")
    err <- if (!nzchar(nom)) "Escribe el nombre de la escala." else if (!grepl("^[[:alpha:]][[:alnum:]_.]*$", pre)) "El prefijo debe empezar con una letra y no tener espacios." else
      if (pre %in% otros) "Ya hay una escala con ese prefijo." else if (!length(it)) "Marca los ítems de la escala."
    if (!is.null(err)) return(avisar(err, "error"))
    e <- if (i > 0) rv$escalas[[i]] else list(id = clave_escala(), inversos = character())
    cambio <- !identical(e$items, it); e$nombre <- nom; e$prefijo <- pre; e$items <- it; e$inversos <- intersect(e$inversos, it)
    if (cambio) {
      e$misma <- NULL
      obs <- unique(normalizar_texto(aplicar_uniones(unlist(lapply(rv$crudo[it], as.character)), e$uniones)))
      if (is.null(e$alternativas) || isTRUE(e$por_item) || isTRUE(e$sospecha) || length(setdiff(stats::na.omit(obs), normalizar_texto(e$alternativas)))) e <- completar_escala(rv$crudo, e)
    }
    if (i > 0) rv$escalas[[i]] <- e else rv$escalas <- c(rv$escalas, list(e))
    avisar(paste0("Escala guardada: ", nom, " (", length(it), " ítems)."))
    if (i > 0 && i < length(rv$escalas)) editando(i + 1) else { editando(0); forma(forma() + 1) }
  })
  observeEvent(input$borrar_escala, {
    i <- input$borrar_escala$i; it <- rv$escalas[[i]]$items; editando(0)
    rv$escalas <- rv$escalas[-i]
    p <- lapply(rv$puntajes, function(s) { s$items <- setdiff(s$items, it); s }); rv$puntajes <- Filter(function(s) length(s$items) > 0, p)
  })
  output$lista_escalas <- renderUI({
    if (!length(rv$escalas)) return(p(class = "text-secondary", "Aún no hay escalas."))
    sin <- setdiff(items(), unlist(lapply(rv$escalas, `[[`, "items")))
    tagList(lapply(seq_along(rv$escalas), function(i) { e <- rv$escalas[[i]]; n <- length(app$items_validos(e))
      div(class = "d-flex justify-content-between align-items-center border-bottom py-2",
        div(strong(e$nombre), div(class = "small text-secondary", paste0(n, " ítems: ", e$prefijo, "1 a ", e$prefijo, n))),
        div(class = "text-nowrap", accion("editar_escala", list(i = i), "Editar"), " ", accion("borrar_escala", list(i = i), "Eliminar"))) }),
      if (length(sin)) div(class = "mt-3", aviso_ui("warning", paste0(cuantos(length(sin), "ítem no pertenece a ninguna escala y no estará en la base final: ", "ítems no pertenecen a ninguna escala y no estarán en la base final: ")),
                                                   tags$ul(class = "mb-0 ps-3", lapply(utils::head(corto(sin), 5), tags$li)))))
  })
}

paso5_ui <- function() tagList(
  encabezado(5, "Ordena las alternativas de menor a mayor y marca los ítems inversos."),
  si_hay_escalas(uiOutput("cod_elegir"), layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      card(card_header("Alternativas, de menor a mayor"), card_body(uiOutput("cod_alternativas"))),
      card(card_header("Ítems inversos"), card_body(uiOutput("cod_inversos")))),
    card(card_header("Antes y después"), card_body(uiOutput("cod_problemas"), DT::DTOutput("cod_previa")))))

paso5_server <- function(input, output, session, app) {
  rv <- app$rv
  output$cod_elegir <- renderUI({
    n <- length(rv$escalas); req(n > 0); sel <- isolate(input$cod_esc); if (!isTRUE(sel %in% as.character(seq_len(n)))) sel <- "1"
    radioButtons("cod_esc", "Escala", inline = TRUE, selected = sel, choiceValues = as.character(seq_len(n)),
                 choiceNames = lapply(rv$escalas, function(e) paste0(e$nombre, if (isTRUE(e$confirmado)) " \u2713")))
  })
  k <- reactive({ i <- as.integer(input$cod_esc %||% 1); req(i <= length(rv$escalas)); i })
  poner <- function(...) { e <- rv$escalas[[k()]]; x <- list(...); for (n in names(x)) e[[n]] <- x[[n]]; rv$escalas[[k()]] <- e }
  # --- Unir alternativas mal escritas ---
  par_union <- function(o, f) paste(sort(normalizar_texto(c(o, f))), collapse = " = ")
  propuestas <- reactive({
    e <- rv$escalas[[k()]]; if (isTRUE(e$por_item) || isTRUE(e$sospecha)) return(data.frame())
    s <- sugerir_uniones(rv$crudo, e$items, e$uniones); en <- normalizar_texto(e$alternativas)
    s <- s[normalizar_texto(s$original) %in% en & normalizar_texto(s$final) %in% en, ]
    s[!vapply(seq_len(nrow(s)), function(i) par_union(s$original[i], s$final[i]) %in% e$distintas, logical(1)), ]
  })
  # Si el usuario no cambió la lista, se vuelve a ordenar; si la cambió, se respeta su orden
  cambiar_uniones <- function(u) {
    e <- rv$escalas[[k()]]; intacta <- identical(e$alternativas, detectar_alternativas(rv$crudo, e$items, e$uniones)$tabla$respuesta)
    nuevas <- detectar_alternativas(rv$crudo, e$items, u)$tabla$respuesta; e$uniones <- u
    if (intacta) { ini <- e$inicio; e <- completar_escala(rv$crudo, e); if (ini != "original") e$inicio <- ini }
    else {
      vuelven <- nuevas[!normalizar_texto(nuevas) %in% normalizar_texto(e$alternativas) & normalizar_texto(nuevas) %in% normalizar_texto(setdiff(rv$escalas[[k()]]$uniones$original, u$original))]
      e$alternativas <- c(e$alternativas[!normalizar_texto(e$alternativas) %in% normalizar_texto(u$original)], vuelven); if (length(vuelven)) e$confirmado <- FALSE
    }
    rv$escalas[[k()]] <- e
  }
  unir_alternativas <- function(o, f) {
    e <- rv$escalas[[k()]]; if (!all(c(o, f) %in% e$alternativas) || o == f) return()
    if (length(e$alternativas) < 3) return(avisar("Se necesitan al menos dos alternativas.", "error"))
    u <- e$uniones; if (NROW(u)) u$final[normalizar_texto(u$final) == normalizar_texto(o)] <- f
    cambiar_uniones(rbind(u, data.frame(original = o, final = f, stringsAsFactors = FALSE)))
    avisar(paste0("\u201c", o, "\u201d ahora cuenta como \u201c", f, "\u201d."))
  }
  observeEvent(input$cod_unir, { x <- input$cod_unir; unir_alternativas(x$o, x$f) })
  observeEvent(input$cod_distintas, { x <- input$cod_distintas; poner(distintas = unique(c(rv$escalas[[k()]]$distintas, par_union(x$o, x$f)))) })
  observeEvent(input$cod_unir_mano, {
    if (!nzchar(input$cod_u1) || !nzchar(input$cod_u2) || input$cod_u1 == input$cod_u2) return(avisar("Elige dos alternativas diferentes.", "error"))
    unir_alternativas(input$cod_u1, input$cod_u2)
  })
  observeEvent(input$cod_separar, { u <- rv$escalas[[k()]]$uniones[-input$cod_separar$i, ]; cambiar_uniones(if (nrow(u)) u) })
  propuesta_ui <- function(p) aviso_ui("warning",
    p(class = "mb-1", strong(paste0("\u201c", p$original, "\u201d"), .noWS = "after"), " se parece a ", strong(paste0("\u201c", p$final, "\u201d"), .noWS = "after"), ", y nunca aparecen juntas en la misma pregunta. ¿Son la misma alternativa?"),
    p(class = "small mb-2", paste0("\u201c", p$original, "\u201d: ", cuantos(p$n, "respuesta", "respuestas"), if (grepl(",", p$items)) ", en los ítems " else ", en el ítem ", p$items, ".")),
    accion("cod_unir", list(o = p$original, f = p$final), paste0("Unir en \u201c", p$final, "\u201d"), class = "btn btn-sm btn-primary me-1 mb-1"),
    accion("cod_unir", list(o = p$final, f = p$original), paste0("Unir en \u201c", p$original, "\u201d"), class = "btn btn-sm btn-outline-primary me-1 mb-1"),
    accion("cod_distintas", list(o = p$original, f = p$final), "Son distintas", class = "btn btn-sm btn-outline-primary mb-1"))
  output$cod_alternativas <- renderUI({
    prop <- propuestas(); e <- rv$escalas[[k()]]
    if (isTRUE(e$por_item)) return(por_item_ui(e, app$items_validos(e)))
    if (isTRUE(e$sospecha)) return(sospecha_ui())      # la lista mezclada solo confundiría
    u <- e$uniones; a <- e$alternativas; cod <- app$codigos(e); n <- length(a)
    falt <- e$faltantes[!normalizar_texto(e$faltantes) %in% normalizar_texto(a)]
    suel <- intersect(e$sueltas, a)
    num <- numero_alternativa(normalizar_texto(a)); numerica <- !anyNA(num)
    repetidos <- numerica && anyDuplicated(num) > 0   # numerar de corrido daría puntajes equivocados
    tagList(
      lapply(seq_len(nrow(prop)), function(i) propuesta_ui(prop[i, ])),
      if (repetidos && !nrow(prop)) aviso_ui("warning", "Hay alternativas distintas con el mismo número. Si son la misma, únelas más abajo. Si son de preguntas distintas, elige ", strong("Cada ítem tiene sus propias alternativas", .noWS = "after"), ".")
      else if (!isTRUE(e$confirmado) && !nrow(prop)) aviso_ui("warning",
        if (length(suel)) p(class = "mb-2", "No parece una alternativa del cuestionario: ", strong(paste(suel, collapse = ", "), .noWS = "after"), ". Si es otra forma de escribir una alternativa, únela más abajo. Si es un error, quítala con \u00d7 y esa respuesta quedará vacía."),
        if (length(falt)) tagList(p(class = "mb-2", "Nadie marcó ", strong(paste(falt, collapse = ", "), .noWS = "after"), ". Si está en tu cuestionario, agrégala: de lo contrario, todos los números quedarán corridos."),
          actionButton("cod_completar", "Agregar", class = "btn-sm btn-primary"), " ")
        else p(class = "mb-2", "Revisa que el orden sea correcto."),
        actionButton("cod_confirmar", "El orden es correcto así", class = "btn-sm btn-outline-primary")),
      tags$table(class = "tabla-ed angosta", tags$tbody(lapply(seq_len(n), function(i) tags$tr(tags$td(span(class = "codigo", cod[i])), tags$td(a[i]),
        tags$td(class = "text-end text-nowrap", accion("cod_mover", list(i = i, d = -1), "\u2191", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Subir", a[i]), disabled = i == 1),
          accion("cod_mover", list(i = i, d = 1), "\u2193", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Bajar", a[i]), disabled = i == n),
          accion("cod_quitar", list(i = i), "\u00d7", titulo = paste("Quitar", a[i]))))))),
      if (NROW(u)) div(class = "mt-3", strong("Alternativas unidas"), lapply(seq_len(nrow(u)), function(i)
        div(class = "d-flex justify-content-between align-items-center border-bottom py-1", span(paste0(u$original[i], " \u2192 ", u$final[i])), accion("cod_separar", list(i = i), "Deshacer")))),
      if (n > 2) tags$details(class = "mt-3", tags$summary("Unir dos alternativas que son la misma"),
        div(class = "rango mt-2", selectInput("cod_u1", "Unir", c("Elige" = "", a), selectize = FALSE), selectInput("cod_u2", "con (queda esta)", c("Elige" = "", a), selectize = FALSE),
            div(actionButton("cod_unir_mano", "Unir", class = "btn-outline-primary")))),
      div(class = "mt-3", radioButtons("cod_inicio", "Los números empiezan en", inline = TRUE, selected = e$inicio,
        choices = c(if (!repetidos || e$inicio != "original") c("0" = "0", "1" = "1"), if (numerica) c("Usar los números del formulario" = "original")))),
      div(class = "d-flex gap-2", textInput("cod_nueva", NULL, placeholder = "Otra alternativa"), actionButton("cod_agregar", "Agregar", class = "btn-outline-secondary", style = "height:fit-content")),
      accion("cod_copiar", list(i = 0), "Usar estas alternativas en las demás escalas con las mismas respuestas", class = "btn btn-link btn-sm p-0"),
      if (length(e$items) > 1) accion("cod_por_item", list(si = TRUE), "Cada ítem tiene sus propias alternativas", class = "btn btn-link btn-sm p-0 text-start"))
  })
  # --- Cada ítem con sus propias alternativas ---
  observeEvent(input$cod_por_item, { e <- rv$escalas[[k()]]; si <- isTRUE(input$cod_por_item$si)
    if (!si && !isTRUE(e$por_item)) return(poner(sospecha = FALSE, misma = TRUE))
    e$grupos <- NULL; e$n_opciones <- NULL; e$por_item <- si; e$misma <- if (!si) TRUE
    rv$escalas[[k()]] <- completar_escala(rv$crudo, e) })
  observeEvent(input$cod_opciones, { e <- rv$escalas[[k()]]; n <- as.integer(input$cod_opciones)
    if (isTRUE(e$por_item) && n != e$n_opciones) { e$n_opciones <- n; rv$escalas[[k()]] <- revisar_por_item(e) } })
  observeEvent(input$cod_grupo, { e <- rv$escalas[[k()]]; x <- input$cod_grupo
    if (!isTRUE(e$por_item) || x$g > length(e$grupos)) return()
    if (x$op == "cambiar") { e$grupos[[x$g]]$confirmado <- FALSE; r <- list(e = revisar_por_item(e)) } else r <- editar_grupo(rv$crudo, e, x)
    if (!is.null(r$error)) return(avisar(r$error, "error"))
    rv$escalas[[k()]] <- r$e; if (!is.null(r$aviso)) avisar(r$aviso) })
  observeEvent(input$cod_inicio, if (!identical(input$cod_inicio, rv$escalas[[k()]]$inicio)) poner(inicio = input$cod_inicio))
  observeEvent(input$cod_mover, { a <- rv$escalas[[k()]]$alternativas; i <- input$cod_mover$i; j <- i + input$cod_mover$d
    if (j >= 1 && j <= length(a)) { a[c(i, j)] <- a[c(j, i)]; poner(alternativas = a) } })
  observeEvent(input$cod_quitar, { a <- rv$escalas[[k()]]$alternativas; if (length(a) > 2) poner(alternativas = a[-input$cod_quitar$i]) else avisar("Se necesitan al menos dos alternativas.", "error") })
  observeEvent(input$cod_completar, { e <- rv$escalas[[k()]]
    suel <- intersect(e$sueltas, e$alternativas)      # si se quitó una respuesta suelta, no vuelve
    poner(alternativas = c(setdiff(e$completas, e$sueltas), suel), confirmado = !length(suel)) })
  observeEvent(input$cod_confirmar, poner(confirmado = TRUE))
  observeEvent(input$cod_agregar, { a <- rv$escalas[[k()]]$alternativas; n <- trimws(input$cod_nueva)
    if (!nzchar(n)) return(); if (normalizar_texto(n) %in% normalizar_texto(a)) return(avisar("Esa alternativa ya está en la lista.", "error"))
    e <- rv$escalas[[k()]]
    poner(alternativas = c(a, n), confirmado = FALSE, inicio = if (e$inicio == "original" && is.na(numero_alternativa(normalizar_texto(n)))) "1" else e$inicio)
    avisar("Se agregó al final. Usa las flechas para ubicarla.") })
  observeEvent(input$cod_copiar, { e <- rv$escalas[[k()]]; n <- 0
    for (j in setdiff(which(!vapply(rv$escalas, function(z) isTRUE(z$por_item), logical(1))), k())) { obs <- stats::na.omit(unique(normalizar_texto(aplicar_uniones(unlist(lapply(rv$crudo[rv$escalas[[j]]$items], as.character)), rv$escalas[[j]]$uniones))))
      if (all(obs %in% normalizar_texto(e$alternativas))) { z <- rv$escalas[[j]]; z$alternativas <- e$alternativas; z$inicio <- e$inicio; z$confirmado <- TRUE; z$sospecha <- FALSE; rv$escalas[[j]] <- z; n <- n + 1 } }
    avisar(if (n) paste("Alternativas copiadas a", cuantos(n, "escala.", "escalas.")) else "Ninguna otra escala usa las mismas respuestas.") })

  # Solo se redibuja si cambian la escala, su prefijo o sus ítems
  clave_inv <- reactiveVal(NULL)
  observe({ e <- rv$escalas[[k()]]; clave_inv(list(id = e$id, prefijo = e$prefijo, items = app$items_validos(e))) })
  output$cod_inversos <- renderUI({
    c0 <- clave_inv(); req(c0); it <- c0$items; e <- isolate(Find(function(z) z$id == c0$id, rv$escalas)); req(e)
    tagList(p(class = "text-secondary", "Márcalos según el manual del cuestionario: la app no puede deducirlos. Si no hay, sigue adelante."),
      div(class = "lista-items", checkboxGroupInput(paste0("inv_", e$id), NULL, choiceNames = as.list(rotulo_item(e, it)), choiceValues = as.list(it), selected = e$inversos, width = "100%")))
  })
  # El primer valor que envía una lista recién dibujada coincide con lo guardado
  observe({ c0 <- clave_inv(); req(c0); v <- input[[paste0("inv_", c0$id)]]; isolate({ i <- which(vapply(rv$escalas, `[[`, "", "id") == c0$id); req(length(i) == 1); e <- rv$escalas[[i]]
    if (all(v %in% e$items) && !setequal(v, e$inversos) && isTRUE(input$pasos == "p5")) { e$inversos <- as.character(v); rv$escalas[[i]] <- e } }) })
  output$cod_problemas <- renderUI({
    r <- app$res5(); if (!is.null(r$error)) return(lista_avisos(if (any(vapply(rv$escalas, app$pendiente, logical(1)))) "warning" else "danger", strsplit(r$error, "\n")[[1]]))
    e <- rv$escalas[[k()]]; nr <- r$no_reconocidas; if (nrow(nr)) nr <- nr[nr$Escala == e$prefijo, ]
    if (nrow(nr)) aviso_ui("warning", paste0(cuantos(sum(nr$Casos), "respuesta no coincide con ninguna alternativa y quedará vacía: ", "respuestas no coinciden con ninguna alternativa y quedarán vacías: "), paste(utils::head(unique(nr$Respuesta), 6), collapse = ", ")))
  })
  output$cod_previa <- DT::renderDT({
    r <- app$res5(); req(is.null(r$error), nrow(r$datos) > 0); e <- app$a_motor(rv$escalas[[k()]]); n <- nombres_items(e)
    f <- utils::head(seq_len(nrow(r$datos)), 10); ori <- rv$crudo[match(r$datos$ID[f], attr(rv$crudo, "fila_original")), e$items, drop = FALSE]
    d <- data.frame(ID = r$datos$ID[f])
    for (j in seq_along(n)) d[[paste0(n[j], if (j %in% e$inversos) " (inverso)")]] <- paste0(ifelse(is.na(ori[[j]]), "vacío", as.character(ori[[j]])), " \u2192 ", ifelse(is.na(r$datos[[n[j]]][f]), "vacío", r$datos[[n[j]]][f]))
    tabla_dt(d, 5)
  }, server = FALSE)
}
