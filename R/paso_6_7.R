# ============================================================================
# PASO 6: CALIDAD  |  PASO 7: PUNTAJES
# ============================================================================
paso6_ui <- function() tagList(
  encabezado(6, "Revisa los casos con respuestas poco confiables. Solo se excluyen si tú lo decides, y puedes conservar casos puntuales."),
  uiOutput("paso6_cuerpo"), uiOutput("q_vacios"))

# --- Ítems vacíos: quién y qué falta ---
# "ID 45: falta BP3". Muestra las primeras personas y deja el resto plegado.
lista_vacios <- function(v, primeras = 6) {
  fila <- function(i) tags$li(strong(paste0("ID ", v$ID[i]), .noWS = "after"), paste0(if (v$Vacios[i] == 1) ": falta " else ": faltan ", v$Faltan[i]),
                              if (!is.null(v$Decision)) span(class = "text-secondary", paste0(" \u00b7 ", v$Decision[i])))
  n <- nrow(v)
  tagList(tags$ul(class = "mb-1 ps-3", lapply(seq_len(min(n, primeras)), fila)),
          if (n > primeras) tags$details(tags$summary(paste("Ver", cuantos(n - primeras, "persona más", "personas más"))), tags$ul(class = "mb-1 ps-3", lapply((primeras + 1):n, fila))))
}
# Hasta el 20 % de los ítems, y al menos uno. Con uno o dos ítems no se ofrece.
tope_vacios <- function(n) if (n < 3) 0 else max(1, floor(n * .2))

vacios_ui <- function(s, v) {
  v <- v[v$Puntaje == s$nombre, ]; if (!NROW(v)) return(NULL)
  k <- tope_vacios(length(s$items)); m <- s$max_vacios %||% 0; exc <- identical(s$si_falta, "excluir")
  b <- function(op, texto, activa) accion("vacios_op", list(n = s$nombre, op = op), if (activa) "\u2713 ", texto, class = paste("btn btn-sm me-1 mb-1", if (activa) "btn-primary" else "btn-outline-primary"), titulo = paste0(texto, " (", s$nombre, ")"))
  div(class = "nota-grupo", p(class = "mb-1", strong(cuantos(nrow(v), "persona tiene ítems vacíos", "personas tienen ítems vacíos")), " en ", strong(s$nombre, .noWS = "after"), paste0(" (", cuantos(length(s$items), "ítem", "ítems"), "). El ID es la fila en tu Excel.")),
    lista_vacios(v), p(class = "mb-1 mt-2", "¿Qué hacer con estas personas?"),
    b("dejar", "Dejarlas sin este puntaje", !exc && m == 0),
    if (k > 0) b("calcular", paste0("Calcularlo si ", if (max(k, if (!exc) m) == 1) "falta 1 ítem" else paste("faltan hasta", max(k, if (!exc) m), "ítems")), !exc && m > 0),
    b("excluir", "Excluirlas de la base", exc),
    div(class = "small", if (exc && m > 0) paste0("Se excluye a quien tenga más de ", cuantos(m, "ítem vacío", "ítems vacíos"), ". "),
        "Consulta qué indica el manual e informa tu decisión. Para otro límite, edita el puntaje en el paso 7."))
}
# Cambia la decisión de un puntaje
decidir_vacios <- function(s, op) {
  s$si_falta <- if (op == "excluir") "excluir"
  if (op %in% c("dejar", "excluir")) s$max_vacios <- 0
  if (op == "calcular") s$max_vacios <- max(s$max_vacios %||% 0, tope_vacios(length(s$items)))
  s
}

paso6_server <- function(input, output, session, app) {
  rv <- app$rv
  output$paso6_cuerpo <- renderUI({
    n <- app$n_escalas(); if (!n) return(aviso_ui("info", "Primero crea una escala en el paso 4."))
    rv$version; q <- isolate(rv$calidad)
    dec <- function(id, v) radioButtons(id, "¿Qué hacer con estos casos?", c("Conservarlos" = "no", "Excluirlos" = "si"), selected = if (v) "si" else "no", inline = TRUE)
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
      card(card_header("Respuestas invariables"), card_body(p(class = "text-secondary", "Personas que marcaron la misma opción en todos los ítems de una escala."),
        if (n > 1) sliderInput("q_n", "Señalar si ocurre en al menos estas escalas", 1, n, min(q$n %||% n, n), step = 1, ticks = FALSE),
        uiOutput("q_inv"), dec("q_inv_dec", q$invariables), uiOutput("q_inv_cons"))),
      card(card_header("Casos atípicos (Mahalanobis)"), card_body(p(class = "text-secondary", "Patrones de respuesta muy distintos al resto. Pueden ser respuestas reales: decide con cautela y justifícalo en tu informe."),
        selectInput("q_p", con_ayuda("Nivel de significancia", "Con p < .01 se señalan más casos; con p < .001, solo los más extremos."), c("p < .001 (recomendado)" = "0.001", "p < .01" = "0.01"), selected = as.character(q$p), selectize = FALSE),
        uiOutput("q_ati"), dec("q_ati_dec", q$mahalanobis), uiOutput("q_ati_cons"))))
  })
  observeEvent(input$q_n, rv$calidad$n <- input$q_n)
  observeEvent(input$q_p, rv$calidad$p <- as.numeric(input$q_p))
  observeEvent(input$q_inv_dec, rv$calidad$invariables <- input$q_inv_dec == "si")
  observeEvent(input$q_ati_dec, rv$calidad$mahalanobis <- input$q_ati_dec == "si")
  # Casos señalados, aunque todavía no se excluyan
  senalar <- function(que) {
    cf <- app$config(6)
    if (que == "inv") { cf$calidad$invariables <- TRUE; cf$calidad$mahalanobis <- FALSE; cf$calidad$conservar_ids <- NULL }
    else { cf$calidad$mahalanobis <- TRUE; cf$calidad$conservar_ids <- setdiff(as.integer(rv$calidad$cons_inv), as.integer(rv$calidad$cons_ati)) }
    app$correr(cf)
  }
  inv <- reactive({ req(length(rv$escalas)); r <- senalar("inv"); if (!is.null(r$error)) return(r); list(casos = r$excluidos[grepl("^Respuestas invariables \\(", r$excluidos$Motivo), ]) })
  ati <- reactive({ req(length(rv$escalas)); r <- senalar("ati"); if (!is.null(r$error)) return(r); r$atipicos })
  output$q_inv <- renderUI({ r <- inv(); if (!is.null(r$error)) return(aviso_ui("danger", r$error))
    d <- r$casos; if (!nrow(d)) return(p(strong("Ningún caso señalado.")))
    tagList(p(strong(nrow(d)), if (nrow(d) == 1) " caso señalado" else " casos señalados", " (el ID es la fila en tu Excel)"), div(class = "desplaza", style = "max-height:220px", tabla_simple(d))) })
  output$q_ati <- renderUI({ r <- ati(); if (!is.null(r$error)) return(aviso_ui("danger", r$error)); if (!is.null(r$aviso)) return(aviso_ui("info", r$aviso))
    d <- r$casos; if (!nrow(d)) return(p(strong("Ningún caso señalado."))); d$p <- ifelse(d$p < .001, "< .001", sub("^0", "", sprintf("%.3f", d$p))); d$D2 <- sprintf("%.2f", d$D2)
    names(d)[2] <- "Distancia (D\u00b2)"
    tagList(p(strong(nrow(d)), if (nrow(d) == 1) " caso señalado" else " casos señalados", " (el ID es la fila en tu Excel)"), div(class = "desplaza", style = "max-height:220px", tabla_simple(d)),
            if (r$sin_evaluar) p(class = "small text-secondary", cuantos(r$sin_evaluar, "caso con ítems vacíos no se evaluó.", "casos con ítems vacíos no se evaluaron."))) })
  elegir <- function(id, ids, sel) selectizeInput(id, "Conservar de todas formas (opcional)", ids, selected = intersect(sel, ids), multiple = TRUE, options = list(placeholder = "ID del caso"))
  output$q_inv_cons <- renderUI({ app$n_escalas(); req(input$q_inv_dec == "si"); d <- inv()$casos; req(NROW(d) > 0); elegir("q_cons_inv", as.character(d$ID), isolate(rv$calidad$cons_inv)) })
  output$q_ati_cons <- renderUI({ app$n_escalas(); req(input$q_ati_dec == "si"); d <- ati()$casos; req(NROW(d) > 0); elegir("q_cons_ati", as.character(d$ID), isolate(rv$calidad$cons_ati)) })
  observeEvent(input$q_cons_inv, if (!setequal(input$q_cons_inv, rv$calidad$cons_inv)) rv$calidad$cons_inv <- input$q_cons_inv, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$q_cons_ati, if (!setequal(input$q_cons_ati, rv$calidad$cons_ati)) rv$calidad$cons_ati <- input$q_cons_ati, ignoreNULL = FALSE, ignoreInit = TRUE)
  output$q_vacios <- renderUI({
    req(length(rv$escalas)); r <- app$res5(); req(is.null(r$error))
    l <- lapply(rv$escalas, function(e) { v <- items_vacios(r$datos, nombres_items(app$a_motor(e))); if (nrow(v)) div(class = "mb-3", strong(paste0(e$nombre, ": ")), cuantos(nrow(v), "persona", "personas"), lista_vacios(v)) })
    l <- Filter(Negate(is.null), l)
    card(card_header("Ítems vacíos"), card_body(if (!length(l)) p(strong("Nadie dejó ítems vacíos.")) else tagList(
      p(class = "text-secondary", "Personas que siguen en tu muestra y tienen respuestas vacías. En el paso 7, al crear los puntajes, decides qué hacer con ellas."), l)))
  })
}

paso7_ui <- function() tagList(
  encabezado(7, "Crea el total o las dimensiones de cada escala. Los ítems inversos ya están invertidos."),
  si_hay_escalas(layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    card(card_header(textOutput("pun_titulo", inline = TRUE)), card_body(uiOutput("pun_form"))),
    card(card_header("Puntajes"), card_body(actionButton("pun_totales", "Crear el puntaje total de cada escala", class = "btn-outline-primary mb-2"), uiOutput("pun_lista"))))))

# "2, 4, 6-9" -> 2 4 6 7 8 9
leer_numeros <- function(x) {
  p <- strsplit(gsub("\\s*[-\u2013]\\s*", "-", trimws(x)), "[,; ]+")[[1]]; p <- p[nzchar(p)]
  if (!length(p) || !all(grepl("^[0-9]{1,3}(-[0-9]{1,3})?$", p))) return(NULL)
  sort(unique(unlist(lapply(strsplit(p, "-"), function(v) { v <- as.integer(v); seq(v[1], v[length(v)]) }))))
}

paso7_server <- function(input, output, session, app) {
  rv <- app$rv; editando <- reactiveVal(0); observeEvent(rv$version, editando(0))
  output$pun_titulo <- renderText(if (editando() > 0) paste("Editar:", rv$puntajes[[editando()]]$nombre) else "Nuevo puntaje o dimensión")
  de_escala <- function(s) which(vapply(rv$escalas, function(e) any(s$items %in% e$items), logical(1)))[1]
  output$pun_form <- renderUI({
    req(length(rv$escalas) > 0)
    i <- editando(); s <- if (i > 0) isolate(rv$puntajes[[i]]) else list(nombre = "", metodo = "suma", max_vacios = 0)
    esc <- if (i > 0) de_escala(s) else isolate(as.integer(input$pun_esc %||% 1)); if (is.na(esc) || esc > length(rv$escalas)) esc <- 1
    tagList(textInput("pun_nombre", "Nombre", s$nombre, placeholder = "Vigor"),
      selectInput("pun_esc", "Escala", stats::setNames(seq_along(rv$escalas), vapply(rv$escalas, `[[`, "", "nombre")), esc, selectize = FALSE),
      div(class = "d-flex gap-2 align-items-end", textInput("pun_nums", "Números de los ítems", placeholder = "2, 4, 6-9"), div(class = "mb-3", actionButton("pun_marcar", "Marcar", class = "btn-outline-primary"))),
      uiOutput("pun_items_ui"),
      radioButtons("pun_metodo", "Cálculo", c("Suma" = "suma", "Promedio" = "promedio"), s$metodo, inline = TRUE),
      numericInput("pun_vacios", con_ayuda("Ítems vacíos permitidos por persona", "Con 0, a quien le falte un ítem no se le calcula el puntaje. Consulta si tu manual permite vacíos."), s$max_vacios, min = 0, step = 1),
      p(class = "small text-secondary", "Un ítem vacío nunca se cuenta como 0. Si permites vacíos, la suma se ajusta en proporción a lo respondido y puede tener decimales."),
      radioButtons("pun_falta", "A quien quede sin puntaje", c("Conservarlo en la base" = "dejar", "Excluirlo" = "excluir"), s$si_falta %||% "dejar", inline = TRUE),
      div(actionButton("pun_guardar", "Guardar puntaje", class = "btn-primary"), if (i > 0) actionButton("pun_nuevo", "Crear otro", class = "btn-outline-secondary")))
  })
  items <- reactive({ i <- as.integer(input$pun_esc %||% 1); req(i <= length(rv$escalas)); app$items_validos(rv$escalas[[i]]) })
  output$pun_items_ui <- renderUI({ it <- items(); e <- isolate(rv$escalas[[as.integer(input$pun_esc)]]); i <- editando()
    div(class = "lista-items", checkboxGroupInput("pun_items", "Ítems", choiceNames = as.list(corto(rotulo_item(e, it), 110)), choiceValues = as.list(it),
                                                selected = if (i > 0) isolate(rv$puntajes[[i]]$items), width = "100%")) })
  observeEvent(input$pun_marcar, { n <- leer_numeros(input$pun_nums); it <- items()
    if (is.null(n)) return(avisar("Escribe los números separados por comas, por ejemplo: 2, 4, 6-9", "error"))
    if (any(n < 1 | n > length(it))) return(avisar(paste("Esta escala tiene ítems del 1 al", length(it)), "error"))
    updateCheckboxGroupInput(session, "pun_items", selected = it[n]) })
  observeEvent(input$pun_nuevo, editando(0)); observeEvent(input$pun_editar, editando(input$pun_editar$i))
  observeEvent(input$pun_borrar, { editando(0); rv$puntajes <- rv$puntajes[-input$pun_borrar$i] })
  probar <- function(lista) { viejo <- rv$puntajes; rv$puntajes <- lista; r <- app$correr(app$config(7)); if (!is.null(r$error)) { rv$puntajes <- viejo; avisar(r$error, "error"); FALSE } else TRUE }
  observeEvent(input$pun_guardar, {
    if (!length(input$pun_items)) return(avisar("Marca los ítems del puntaje.", "error"))
    s <- list(nombre = gsub("\\s+", "_", trimws(input$pun_nombre)), items = input$pun_items, metodo = input$pun_metodo, max_vacios = max(0, input$pun_vacios %||% 0, na.rm = TRUE))
    if (identical(input$pun_falta, "excluir")) s$si_falta <- "excluir"
    i <- editando(); l <- rv$puntajes; if (i > 0) l[[i]] <- s else l <- c(l, list(s))
    if (probar(l)) { avisar(paste("Puntaje guardado:", s$nombre)); editando(0)
      updateTextInput(session, "pun_nombre", value = ""); updateTextInput(session, "pun_nums", value = ""); updateCheckboxGroupInput(session, "pun_items", selected = character()) }
  })
  observeEvent(input$pun_totales, {
    l <- rv$puntajes; ya <- vapply(l, `[[`, "", "nombre")
    nv <- lapply(rv$escalas, function(e) list(nombre = nombre_valido(e$nombre), items = app$items_validos(e), metodo = "suma", max_vacios = 0))
    nv <- Filter(function(s) !s$nombre %in% ya, nv); if (!length(nv)) return(avisar("Los puntajes totales ya están creados."))
    if (probar(c(l, nv))) avisar(cuantos(length(nv), "puntaje creado.", "puntajes creados."))
  })
  # Las mismas opciones aparecen en los pasos 7 y 8
  observeEvent(input$vacios_op, { l <- rv$puntajes; i <- match(input$vacios_op$n, vapply(l, `[[`, "", "nombre")); req(!is.na(i), input$vacios_op$op %in% c("dejar", "calcular", "excluir"))
    l[[i]] <- decidir_vacios(l[[i]], input$vacios_op$op); if (probar(l) && editando() == i) editando(0) })
  output$pun_lista <- renderUI({
    if (!length(rv$puntajes)) return(p(class = "text-secondary", "Aún no hay puntajes."))
    r <- app$res(); num <- function(f, x) if (all(is.na(x))) "\u2013" else sprintf("%.2f", f(x, na.rm = TRUE))
    tagList(lista_avisos("danger", if (!is.null(r$error)) strsplit(r$error, "\n")[[1]]), lapply(seq_along(rv$puntajes), function(i) { s <- rv$puntajes[[i]]; x <- r$datos[[s$nombre]]
      div(class = "border-bottom py-2", div(class = "d-flex justify-content-between gap-2", div(strong(s$nombre), span(class = "text-secondary", paste0(" \u00b7 ", s$metodo, " de ", length(s$items), " ítems")),
        div(class = "small", paste(app$nombre(s$items), collapse = ", ")),
        if (length(x)) div(class = "small text-secondary", paste0("M = ", num(mean, x), " \u00b7 DE = ", num(stats::sd, x), " \u00b7 rango ", num(min, x), " a ", num(max, x), if (anyNA(x)) paste0(" \u00b7 ", sum(is.na(x)), " vacíos")))),
        div(class = "text-nowrap", accion("pun_editar", list(i = i), "Editar"), " ", accion("pun_borrar", list(i = i), "Eliminar"))),
        if (NROW(r$vacios)) vacios_ui(s, r$vacios)) }))
  })
}
