# ============================================================================
# PASO 3: PARTICIPANTES (edad, respuestas abiertas y exclusiones)
# ============================================================================
paso3_ui <- function() tagList(
  encabezado(3, "Ordena lo que escribieron a mano y decide a quién conservar. Nadie se excluye sin que lo indiques."),
  navset_card_tab(id = "tab3",
    nav_panel("Edad", uiOutput("edad_var"), uiOutput("edad_estado")),
    nav_panel("Respuestas abiertas", uiOutput("abierta_var"), uiOutput("abierta_tabla"), uiOutput("abierta_hechas")),
    nav_panel("Criterios de exclusión", layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      div(uiOutput("sugerencia_consent"), h3(class = "h6", "Agregar un criterio"), uiOutput("form_criterio")),
      div(h3(class = "h6", "Casos en cada paso"), uiOutput("cascada"))))))

METODOS_ABIERTA <- c("Agrupar respuestas parecidas" = "agrupar", "Departamentos del Perú" = "departamento", "Carreras universitarias" = "carrera",
                     "Universidades" = "universidad", "Ciclo académico (número)" = "ciclo", "Tiempo de relación (en meses)" = "tiempo_relacion")
MAX_FILAS <- 300

paso3_server <- function(input, output, session, app) {
  rv <- app$rv
  socio <- reactive({ co <- app$columnas(); co[co$tipo == "sociodemografica", ] })

  # --- Edad ---
  output$edad_var <- renderUI({
    req(rv$crudo); rv$version; s <- socio()
    selectInput("edad", "¿Qué columna tiene la edad?", c("Ninguna" = "", stats::setNames(s$original, s$nuevo)), selected = isolate(rv$edad) %||% "", selectize = FALSE)
  })
  observeEvent(input$edad, rv$edad <- if (nzchar(input$edad)) input$edad, ignoreInit = TRUE)
  revision <- reactive({ req(rv$crudo, rv$edad); limpiar_edad(rv$crudo[[rv$edad]]) })
  output$edad_estado <- renderUI({
    if (is.null(rv$edad)) return(p(class = "text-secondary", "Si tu formulario no pregunta la edad, sigue con la siguiente pestaña."))
    r <- revision(); n <- function(e) sum(r$estado %in% e)
    malas <- unique(r$original[!r$estado %in% c("ok", "vacía")])
    hechas <- isolate(rv$corr[rv$corr$col == rv$edad, ])
    tagList(
      p(strong(n("ok")), " edades listas \u00b7 ", strong(n("vacía")), " vacías \u00b7 ", strong(nrow(r) - n(c("ok", "vacía"))), " por revisar",
        if (n("ok")) paste0(" \u00b7 de ", min(r$edad, na.rm = TRUE), " a ", max(r$edad, na.rm = TRUE), " años")),
      if (length(malas)) tagList(aviso_ui("warning", "Estas respuestas no se pueden interpretar. Escribe la edad correcta o déjalas en blanco para que queden vacías."),
        tags$table(class = "tabla-ed", tags$thead(tags$tr(tags$th("Respuesta"), tags$th("Problema"), tags$th("Edad correcta"))),
          tags$tbody(lapply(seq_along(malas), function(i) tags$tr(tags$td(malas[i]), tags$td(r$estado[match(malas[i], r$original)]),
            tags$td(textInput(paste0("ed_", rv$version, "_", match(rv$edad, names(rv$crudo)), "_", i), NULL,
                              if (malas[i] %in% hechas$original) hechas$final[match(malas[i], hechas$original)] else "")))))),
        actionButton("guardar_edad", "Guardar edades", class = "btn-primary mt-3")))
  })
  observeEvent(input$guardar_edad, {
    r <- revision(); malas <- unique(r$original[!r$estado %in% c("ok", "vacía")])
    val <- vapply(seq_along(malas), function(i) trimws(input[[paste0("ed_", rv$version, "_", match(rv$edad, names(rv$crudo)), "_", i)]] %||% ""), "")
    mal <- val != "" & limpiar_edad(val)$estado != "ok"
    if (any(mal)) return(avisar(paste0("No es una edad válida: ", val[mal][1]), "error"))
    rv$corr <- rbind(rv$corr[rv$corr$col != rv$edad, ],
                     data.frame(col = rep(rv$edad, sum(val != "")), original = malas[val != ""], final = val[val != ""]))
    avisar("Edades guardadas.")
  })

  # --- Respuestas abiertas ---
  textos <- reactive({
    s <- socio(); s <- s[!s$original %in% rv$edad, ]
    s[vapply(s$original, function(o) !inherits(rv$crudo[[o]], "POSIXt"), logical(1)), ]
  })
  output$abierta_var <- renderUI({
    req(rv$crudo); s <- textos()
    if (!nrow(s)) return(p("No hay datos del participante para limpiar."))
    n <- vapply(s$original, function(o) length(unique(stats::na.omit(as.character(rv$crudo[[o]])))), integer(1))
    o <- order(-n); sel <- isolate(input$abierta); if (!isTRUE(sel %in% s$original)) sel <- s$original[o[1]]
    layout_columns(col_widths = c(6, 6),
      selectInput("abierta", "Variable", stats::setNames(s$original[o], paste0(s$nuevo[o], " (", n[o], " respuestas distintas)")), sel, selectize = FALSE),
      selectInput("metodo", con_ayuda("Cómo unificar", "Agrupar compara las respuestas entre sí. Las demás opciones las comparan con una lista de nombres correctos."), METODOS_ABIERTA, selectize = FALSE))
  })
  observeEvent(input$abierta, {
    n <- app$nombre(input$abierta); m <- "agrupar"
    for (k in c("departamento", "carrera", "universidad", "ciclo", "tiempo_relacion")) if (grepl(paste0("^", k), n, ignore.case = TRUE)) m <- k
    updateSelectInput(session, "metodo", selected = m)
  })
  propuesta <- reactive({
    req(rv$crudo, input$abierta %in% names(rv$crudo), input$metodo); x <- rv$crudo[[input$abierta]]
    d <- tryCatch(if (input$metodo == "agrupar") sugerir_agrupaciones(x) else sugerir_normalizacion(x, input$metodo),
                  error = function(e) { avisar(conditionMessage(e), "error"); sugerir_agrupaciones(x) })
    d$marcar <- d$confianza == "alta" & d$final != d$original
    ya <- isolate(rv$corr[rv$corr$col == input$abierta, ])
    if (nrow(ya)) { i <- match(d$original, ya$original); d$final[!is.na(i)] <- ya$final[i[!is.na(i)]]; d$marcar <- !is.na(i) }
    d[order(!(d$confianza == "revisar"), !(d$final != d$original), -d$n), ]
  })
  id_ab <- reactiveVal(0); observeEvent(propuesta(), id_ab(id_ab() + 1), priority = 10)
  output$abierta_tabla <- renderUI({
    d <- propuesta(); k <- id_ab(); if (!nrow(d)) return(p("Esta columna no tiene respuestas."))
    m <- utils::head(d, MAX_FILAS)
    tagList(
      p(class = "text-secondary", "Marca los cambios que quieras aplicar. Puedes editar la respuesta final. Las señaladas con \u201cRevisar\u201d no están marcadas: confírmalas tú."),
      if (nrow(d) > MAX_FILAS) aviso_ui("warning", paste("Hay", nrow(d), "respuestas distintas. Se muestran", MAX_FILAS, "; el resto quedará sin cambios.")),
      div(class = "desplaza", tags$table(class = "tabla-ed",
        tags$thead(tags$tr(tags$th("Cambiar"), tags$th("Respuesta original"), tags$th("Casos"), tags$th("Respuesta final"), tags$th("Motivo"))),
        tags$tbody(lapply(seq_len(nrow(m)), function(i) tags$tr(
          tags$td(checkboxInput(paste0("abm_", k, "_", i), span(class = "visually-hidden", paste("Cambiar", m$original[i])), m$marcar[i])),
          tags$td(m$original[i]), tags$td(m$n[i]), tags$td(textInput(paste0("abf_", k, "_", i), NULL, m$final[i])),
          tags$td(if (m$confianza[i] == "revisar") span(class = "badge text-bg-warning me-1", "Revisar"), span(class = "small text-secondary", m$motivo[i]))))))),
      actionButton("guardar_abierta", "Guardar cambios", class = "btn-primary mt-3"))
  })
  observeEvent(input$guardar_abierta, {
    d <- utils::head(propuesta(), MAX_FILAS); k <- id_ab(); i <- seq_len(nrow(d))
    mar <- vapply(i, function(j) isTRUE(input[[paste0("abm_", k, "_", j)]]), logical(1))
    fin <- vapply(i, function(j) trimws(input[[paste0("abf_", k, "_", j)]] %||% d$final[j]), "")
    olvid <- !mar & fin != d$final
    mar <- (mar | olvid) & fin != d$original            # editar el texto equivale a marcarlo
    rv$corr <- rbind(rv$corr[rv$corr$col != input$abierta, ], data.frame(col = rep(input$abierta, sum(mar)), original = d$original[mar], final = fin[mar]))
    vacias <- sum(mar & fin == "")
    avisar(paste0(cuantos(sum(mar), "respuesta distinta se cambiará en ", "respuestas distintas se cambiarán en "), app$nombre(input$abierta), ".", if (vacias) paste0(" ", vacias, " quedarán vacías.")))
  })
  output$abierta_hechas <- renderUI({
    cr <- rv$corr[!rv$corr$col %in% rv$edad, ]; if (is.null(cr) || !nrow(cr)) return(NULL)
    div(class = "mt-3 border-top pt-3", h3(class = "h6", "Variables corregidas"), lapply(unique(cr$col), function(v)
      div(class = "mb-1", app$nombre(v), paste0(": ", cuantos(sum(cr$col == v), "cambio ", "cambios ")), accion("quitar_corr", list(i = match(v, names(rv$crudo))), "Deshacer"))))
  })
  observeEvent(input$quitar_corr, rv$corr <- rv$corr[rv$corr$col != names(rv$crudo)[input$quitar_corr$i], ])

  # --- Exclusiones ---
  # --- Consentimiento: se muestran todas las respuestas y el usuario confirma ---
  cons_var <- reactiveVal(NULL)   # solo cambia si cambia la pregunta, para no perder lo marcado
  observe({
    if (is.null(rv$crudo)) return(cons_var(NULL))
    co <- app$columnas(); usadas <- unlist(lapply(rv$excl, `[[`, "variable"))
    cons_var(setdiff(co$original[co$tipo == "consentimiento"], usadas)[1])
  })
  cons_valores <- reactive({
    o <- req(cons_var()); x <- rv$crudo[[o]]; cr <- rv$corr[rv$corr$col == o, ]
    conteo_valores(if (nrow(cr)) aplicar_correcciones(x, cr) else x)
  })
  output$sugerencia_consent <- renderUI({
    req(rv$crudo); rv$version; o <- cons_var()
    if (is.null(o) || is.na(o)) {
      co <- app$columnas(); if (any(co$tipo == "consentimiento")) return(NULL)   # ya tiene su criterio
      op <- co[co$tipo %in% c("sociodemografica", "eliminar") & !co$original %in% rv$edad, ]
      op <- op[vapply(op$original, function(v) nrow(conteo_valores(rv$crudo[[v]])) %in% 1:10, logical(1)), ]
      if (!nrow(op)) return(NULL)
      return(aviso_ui("info", p(class = "mb-2", "No encontramos una pregunta de consentimiento. Si tu formulario la tiene, indícala aquí."),
        selectInput("cons_elegir", "Pregunta de consentimiento", c("No tiene" = "", stats::setNames(op$original, corto(op$original, 80))), selectize = FALSE, width = "100%")))
    }
    v <- cons_valores()
    if (!nrow(v)) return(aviso_ui("info", "La pregunta de consentimiento no tiene respuestas."))
    aviso_ui("info", strong("¿Qué respuestas significan que aceptó participar?"), p(class = "small mb-2", corto(o, 160)),
      div(class = "lista-items", checkboxGroupInput("cons_ok", NULL, width = "100%", choiceValues = as.list(v$original), selected = v$original[parece_aceptacion(v$original)],
        choiceNames = lapply(seq_len(nrow(v)), function(i) paste0(v$original[i], " (", cuantos(v$n[i], "persona", "personas"), ")")))),
      uiOutput("cons_previa"), actionButton("usar_consent", "Usar este criterio", class = "btn-sm btn-primary"))
  })
  output$cons_previa <- renderUI({
    v <- cons_valores(); ok <- v$original %in% input$cons_ok; vacias <- nrow(rv$crudo) - sum(v$n)
    if (!any(ok)) return(p(class = "mb-2", "Marca al menos una respuesta."))
    n <- sum(v$n[!ok]) + vacias
    p(class = "mb-2", "Se conservará a quienes marcaron estas respuestas: ", strong(casos(sum(v$n[ok])), .noWS = "after"), ". Los demás se excluirán: ",
      strong(casos(n), .noWS = "after"), paste0(if (vacias) paste0(", contando ", cuantos(vacias, "persona que no respondió", "personas que no respondieron")), "."))
  })
  observeEvent(input$usar_consent, {
    o <- req(cons_var()); ok <- intersect(cons_valores()$original, input$cons_ok)
    if (!length(ok)) return(avisar("Marca al menos una respuesta que signifique que aceptó participar.", "error"))
    rv$excl <- c(rv$excl, list(list(tipo = "categoria", variable = o, valores = ok, accion = "conservar", etiqueta = "No aceptó participar")))
  })
  # La pregunta indicada pasa a ser de consentimiento, igual que si se cambiara en el paso 2
  observeEvent(input$cons_elegir, {
    i <- match(input$cons_elegir, names(rv$crudo)); req(!is.na(i)); co <- app$columnas()
    co$tipo[i] <- "consentimiento"; if (!"Consentimiento" %in% co$nuevo) co$nuevo[i] <- "Consentimiento"
    rv$cols <- co; rv$version <- rv$version + 1
  }, ignoreInit = TRUE)
  output$form_criterio <- renderUI({
    req(rv$crudo); co <- app$columnas()
    ops <- stats::setNames(co$original, corto(ifelse(co$tipo == "item", co$original, co$nuevo), 60))
    sel <- isolate(input$cr_var); if (!isTRUE(sel %in% co$original)) sel <- rv$edad %||% co$original[co$tipo != "eliminar"][1]
    tagList(
      selectInput("cr_tipo", "Criterio", c("Rango de números (p. ej., edad)" = "rango", "Según la respuesta" = "categoria", "No respondió una pregunta" = "vacio",
                                           "Respuestas duplicadas" = "duplicado"), selected = isolate(input$cr_tipo) %||% "rango", selectize = FALSE),
      selectInput("cr_var", "Variable", ops, sel, selectize = FALSE),
      conditionalPanel("input.cr_tipo == 'rango'", layout_columns(col_widths = c(6, 6),
        numericInput("cr_min", "Mínimo", isolate(input$cr_min) %||% 18), numericInput("cr_max", "Máximo", isolate(input$cr_max) %||% NA))),
      conditionalPanel("input.cr_tipo == 'categoria'",
        radioButtons("cr_accion", NULL, c("Conservar solo a quienes respondieron" = "conservar", "Excluir a quienes respondieron" = "excluir")), uiOutput("cr_valores_ui")),
      conditionalPanel("input.cr_tipo == 'duplicado'", radioButtons("cr_cual", "Si alguien respondió dos veces, conservar", c("La primera respuesta" = "primero", "La última" = "ultimo"))),
      uiOutput("cr_previa"), actionButton("agregar_criterio", "Agregar criterio", class = "btn-primary"))
  })
  valores_actuales <- reactive({   # respuestas ya corregidas
    req(input$cr_var %in% names(rv$crudo)); cr <- rv$corr[rv$corr$col == input$cr_var, ]
    conteo_valores(if (nrow(cr)) aplicar_correcciones(rv$crudo[[input$cr_var]], cr) else rv$crudo[[input$cr_var]])
  })
  output$cr_valores_ui <- renderUI({
    v <- valores_actuales()
    selectizeInput("cr_valores", "Respuestas", stats::setNames(v$original, paste0(v$original, " (", v$n, ")")), multiple = TRUE, options = list(placeholder = "Elige una o más"))
  })
  nuevo <- reactive({
    req(input$cr_tipo, input$cr_var); cr <- list(tipo = input$cr_tipo, variable = input$cr_var)
    num <- function(x) if (is.null(x) || is.na(x)) NULL else x
    if (cr$tipo == "rango") { cr$min <- num(input$cr_min); cr$max <- num(input$cr_max); if (is.null(cr$min) && is.null(cr$max)) return(NULL) }
    if (cr$tipo == "categoria") { if (!length(input$cr_valores)) return(NULL); cr$valores <- input$cr_valores; cr$accion <- input$cr_accion }
    if (cr$tipo == "duplicado") cr$conservar <- input$cr_cual
    cr
  })
  prueba <- reactive({ cr <- nuevo(); if (is.null(cr)) NULL else app$correr(app$config(3, c(rv$excl, list(cr)))) })
  output$cr_previa <- renderUI({
    r <- prueba(); if (is.null(r)) return(p(class = "text-secondary", "Completa el criterio para ver a cuántos casos afecta."))
    if (!is.null(r$error)) return(aviso_ui("danger", r$error))
    antes <- app$res3(); req(is.null(antes$error))
    p(class = "mb-2", "Este criterio excluiría ", strong(casos(nrow(antes$datos) - nrow(r$datos))), " y quedarían ", strong(nrow(r$datos), .noWS = "after"), ".")
  })
  observeEvent(input$agregar_criterio, {
    r <- prueba(); if (is.null(r)) return(avisar("Completa el criterio antes de agregarlo.", "error"))
    if (!is.null(r$error)) return(avisar(r$error, "error"))
    rv$excl <- c(rv$excl, list(nuevo())); avisar("Criterio agregado.")
  })
  output$cascada <- renderUI({
    req(rv$crudo); r <- app$res3(); if (!is.null(r$error)) return(lista_avisos("danger", strsplit(r$error, "\n")[[1]]))
    d <- r$resumen; names(d) <- c("Paso", "Excluidos", "Quedan")
    cf <- app$config(3)$exclusiones
    tagList(tabla_simple(d), if (length(cf)) div(class = "mt-3", h3(class = "h6", "Criterios aplicados, en orden"), lapply(seq_along(cf), function(i)
      div(class = "d-flex justify-content-between align-items-center border-bottom py-1", span(corto(etiqueta_criterio(cf[[i]]), 80)), accion("quitar_excl", list(i = i), "Quitar")))))
  })
  observeEvent(input$quitar_excl, rv$excl <- rv$excl[-input$quitar_excl$i])
}
