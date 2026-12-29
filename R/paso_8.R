# ============================================================================
# PASO 8: EXPORTAR
# ============================================================================
paso8_ui <- function() tagList(encabezado(8, "Revisa el resumen antes de descargar."), uiOutput("paso8_cuerpo"))

DESCARGAS <- list(
  base = c("Base de datos limpia", "df_final.xlsx", "Lista para SPSS, JASP, jamovi o R."),
  libro = c("Libro de códigos", "libro_de_codigos.xlsx", "Nombres originales y nuevos, alternativas, correcciones y puntajes."),
  excluidos = c("Casos excluidos", "casos_excluidos.xlsx", "ID y motivo de cada exclusión."),
  tabla = c("Tabla de participantes (APA 7)", "tabla_participantes.docx", "Documento de Word."),
  script = c("Script de R", "limpieza_reproducible.R", "Repite toda la limpieza sin abrir la app."))

paso8_server <- function(input, output, session, app) {
  rv <- app$rv
  output$paso8_cuerpo <- renderUI({
    req(rv$crudo); r <- app$res()
    if (!is.null(r$error)) return(aviso_ui("danger", strong("Corrige esto antes de exportar:"), tags$ul(class = "mb-0", lapply(strsplit(r$error, "\n")[[1]], tags$li))))
    es <- app$estado(); av <- which(vapply(es[1:7], function(e) e$e == "aviso", logical(1)))
    pend <- if (length(av)) paste0("Paso ", av, " (", PASOS[av], "): ", vapply(es[av], `[[`, "", "t"))
    # Los puntajes vacíos se explican abajo, con quién falta y qué hacer
    avisos <- c(pend, r$avisos[!grepl("^El puntaje .* quedó vacío", r$avisos)])
    tagList(if (length(avisos)) lista_avisos("warning", avisos) else aviso_ui("info", strong("Todo listo."), " No hay pendientes en los pasos anteriores."),
      if (NROW(r$vacios)) card(class = "mb-3", card_header("Ítems vacíos"), card_body(lapply(rv$puntajes, vacios_ui, v = r$vacios))),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        div(card(card_header("Descargas"), card_body(
              downloadButton("bajar_zip", "Descargar todo (.zip)", class = "btn-primary mb-2"),
              lapply(names(DESCARGAS), function(d) div(class = "d-flex justify-content-between align-items-center border-bottom py-2",
                div(strong(DESCARGAS[[d]][1]), div(class = "small text-secondary", DESCARGAS[[d]][3])), downloadButton(paste0("bajar_", d), "Descargar", class = "btn-sm btn-outline-primary"))))),
            card(card_header("Texto para la sección Participantes"), card_body(p(redactar_participantes(r)))),
            if (NROW(r$vacios)) card(card_header("Texto sobre los ítems vacíos"), card_body(lapply(redactar_vacios(r), p)))),
        div(card(card_header("Casos en cada paso"), card_body(tabla_simple(r$resumen))),
            card(card_header("Tabla de participantes"), card_body(uiOutput("apa_vars_ui"), uiOutput("apa_cat_ui"), uiOutput("apa_orden"), uiOutput("apa_previa"))))),
      card(card_header("Base final"), card_body(DT::DTOutput("vista_final"))))
  })
  output$vista_final <- DT::renderDT({ r <- app$res(); req(is.null(r$error)); tabla_dt(r$datos, 5) }, server = FALSE)

  socio <- reactive({ co <- app$columnas(); co[co$tipo == "sociodemografica", ] })
  apropiada <- function(x) length(unique(stats::na.omit(x))) <= 15 || is.numeric(x)
  output$apa_vars_ui <- renderUI({
    r <- app$res(); req(is.null(r$error)); s <- socio(); sel <- isolate(input$apa_vars)
    if (is.null(sel)) sel <- s$original[vapply(s$nuevo, function(n) apropiada(r$datos[[n]]), logical(1))]
    selectizeInput("apa_vars", "Variables de la tabla", stats::setNames(s$original, s$nuevo), selected = intersect(sel, s$original), multiple = TRUE)
  })
  # Números con pocos valores que se pueden mostrar con n y % (la base no cambia)
  numericas <- reactive({ d <- app$res()$datos; req(d); s <- socio(); s <- s[s$nuevo %in% vars_apa(), ]
    s[vapply(s$nuevo, function(n) is.numeric(d[[n]]) && length(unique(stats::na.omit(d[[n]]))) %in% 3:30, logical(1)), ] })
  # Las casillas avisan cada clic y se dibujan siempre desde lo guardado: así no se
  # desmarcan cuando la pantalla se vuelve a dibujar
  output$apa_cat_ui <- renderUI({
    s <- numericas(); if (!nrow(s)) return(NULL); i <- match(s$original, names(rv$crudo)); n <- gsub("_", " ", s$nuevo)
    div(class = "mb-3", role = "group", `aria-label` = "Mostrar como categorías",
      div(class = "control-label mb-1", con_ayuda("Mostrar como categorías (n y %)", "Útil para números con pocos valores, como el ciclo. Solo cambia esta tabla: en tu base siguen siendo números.")),
      lapply(seq_along(i), function(k) tags$label(class = "me-3", tags$input(type = "checkbox", class = "form-check-input mover me-2", `aria-label` = n[k],
        checked = if (s$original[k] %in% rv$como_cat) NA, onchange = sprintf("psi('apa_cat',{i:%d,si:this.checked})", i[k])), n[k])))
  })
  observeEvent(input$apa_cat, { o <- names(rv$crudo)[input$apa_cat$i]; rv$como_cat <- if (isTRUE(input$apa_cat$si)) union(rv$como_cat, o) else setdiff(rv$como_cat, o) })
  niveles <- function(orig, x) { v <- sort(unique(as.character(x[!es_vacio(x)]))); o <- rv$orden[[orig]]; c(intersect(o, v), setdiff(v, o)) }
  categ <- reactive({ r <- app$res(); req(is.null(r$error)); s <- socio(); s <- s[s$original %in% input$apa_vars, ]
    s[vapply(s$nuevo, function(n) { x <- r$datos[[n]]; k <- length(unique(stats::na.omit(x))); !is.numeric(x) && k >= 2 && k <= 30 }, logical(1)), ] })
  output$apa_orden <- renderUI({
    s <- categ(); if (!nrow(s)) return(NULL); sel <- input$apa_cual; if (!isTRUE(sel %in% s$original)) sel <- s$original[1]
    v <- niveles(sel, app$res()$datos[[s$nuevo[s$original == sel]]])
    tags$details(open = if (isTRUE(isolate(input$apa_abierto))) NA, ontoggle = "Shiny.setInputValue('apa_abierto', this.open)", class = "mb-3", tags$summary("Ordenar las categorías (p. ej., de Bajo a Alto)"),
      div(class = "pt-2", selectInput("apa_cual", "Variable", stats::setNames(s$original, s$nuevo), sel, selectize = FALSE),
        div(class = "desplaza", style = "max-height:260px", tags$table(class = "tabla-ed angosta", tags$tbody(lapply(seq_along(v), function(i) tags$tr(tags$td(v[i]), tags$td(class = "text-end",
          accion("apa_mover", list(i = i, d = -1), "\u2191", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Subir", v[i]), disabled = i == 1), accion("apa_mover", list(i = i, d = 1), "\u2193", class = "btn btn-sm btn-outline-primary mover", titulo = paste("Bajar", v[i]), disabled = i == length(v))))))))))
  })
  observeEvent(input$apa_mover, { s <- categ(); o <- input$apa_cual; req(o %in% s$original); v <- niveles(o, app$res()$datos[[s$nuevo[s$original == o]]]); i <- input$apa_mover$i; j <- i + input$apa_mover$d
    if (j >= 1 && j <= length(v)) { v[c(i, j)] <- v[c(j, i)]; l <- rv$orden; l[[o]] <- v; rv$orden <- l } })
  datos_apa <- reactive({ r <- app$res(); req(is.null(r$error)); d <- r$datos; s <- socio()
    for (o in intersect(names(rv$orden), s$original)) { n <- s$nuevo[s$original == o]; if (!is.numeric(d[[n]])) d[[n]] <- factor(d[[n]], levels = niveles(o, d[[n]])) }
    for (n in numericas()$nuevo[numericas()$original %in% rv$como_cat]) d[[n]] <- como_categoria(d[[n]])
    d })
  # Si no se tocó la selección, usa las variables apropiadas
  vars_apa <- reactive({ s <- socio(); d <- app$res()$datos
    sel <- if (is.null(input$apa_vars)) s$original[vapply(s$nuevo, function(n) apropiada(d[[n]]), logical(1))] else input$apa_vars
    s$nuevo[s$original %in% sel] })
  output$apa_previa <- renderUI({ req(length(vars_apa()) > 0, nrow(datos_apa()) > 0); t <- tabla_participantes(datos_apa(), vars_apa())
    div(class = "desplaza", style = "max-height:380px", tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Característica"), tags$th(tags$em("n")), tags$th("%"))),
      tags$tbody(lapply(seq_len(nrow(t)), function(i) tags$tr(tags$td(class = if (t$nivel[i] == 2) "ps-4" else "fw-bold", t$Caracteristica[i]), tags$td(t$n[i]), tags$td(t$pct[i])))))) })

  escribir <- function(que, f) {
    r <- app$res(); if (!is.null(r$error)) stop(r$error)
    switch(que, base = guardar_excel(r$datos, f), libro = guardar_excel(libro_codigos(r), f), excluidos = guardar_excel(r$excluidos, f),
      tabla = guardar_tabla_participantes(datos_apa(), vars_apa(), f), script = generar_script(app$config(7), rv$archivo, f, "R", rv$hoja))
  }
  for (d in names(DESCARGAS)) local({ d <- d; output[[paste0("bajar_", d)]] <- downloadHandler(DESCARGAS[[d]][2], function(file) {
    if (d == "tabla" && (!length(vars_apa()) || !nrow(app$res()$datos))) stop("No hay datos para la tabla de participantes.")
    escribir(d, file) }) })
  output$bajar_zip <- downloadHandler("PsyClean_resultados.zip", function(file) {
    dir <- tempfile("psi"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
    q <- names(DESCARGAS); if (!length(vars_apa()) || !nrow(app$res()$datos)) q <- setdiff(q, "tabla")
    for (d in q) escribir(d, file.path(dir, DESCARGAS[[d]][2]))
    zip::zipr(file, list.files(dir, full.names = TRUE))
  }, contentType = "application/zip")
}
