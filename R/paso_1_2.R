# ============================================================================
# PASO 1: CARGAR  |  PASO 2: CLASIFICAR COLUMNAS
# ============================================================================
paso1_ui <- function() tagList(
  encabezado(1, "Usa el archivo tal como lo descargas de Google Forms. Tu archivo original no se modifica."),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
    card(card_body(
      fileInput("archivo", "Archivo de respuestas", accept = c(".xlsx", ".xls", ".csv"), buttonLabel = "Elegir archivo", placeholder = "Excel o CSV", width = "100%"),
      p(class = "text-secondary small", "Si usas la app desde un enlace, quita antes nombres, correos y otros datos que identifiquen a tus participantes."),
      uiOutput("elegir_hoja"),
      div(class = "opcion", p(class = "mb-2", strong("¿Primera vez aquí?"), " Practica con un formulario ficticio de 120 personas."),
          actionButton("usar_ejemplo", "Usar datos de ejemplo", class = "btn-outline-primary")),
      div(class = "opcion", fileInput("avance", con_ayuda("Continuar un avance guardado", "Es el archivo .json que descargas con el botón Guardar avance. También sirve para limpiar nuevas respuestas del mismo formulario."),
          accept = ".json", buttonLabel = "Elegir avance", placeholder = "Opcional", width = "100%"), uiOutput("avance_espera")))),
    uiOutput("resumen_carga")))

paso1_server <- function(input, output, session, app) {
  rv <- app$rv; pendiente <- reactiveVal(NULL)
  leer <- function(p, hoja = 1) {
    d <- tryCatch(leer_formulario(p$ruta, p$nombre, hoja), error = function(e) { avisar(conditionMessage(e), "error"); NULL })
    if (is.null(d)) return()
    app$cargar(d, p$nombre, p$ruta, hoja, isTRUE(p$ejemplo))
    if (!is.null(en_espera())) abrir_avance()
  }
  # El avance se puede subir antes o después del Excel
  en_espera <- reactiveVal(NULL)
  abrir_avance <- function() {
    x <- tryCatch(avance_desde_json(en_espera(), rv$crudo), error = function(e) { avisar(conditionMessage(e), "error"); NULL })
    en_espera(NULL); if (is.null(x)) return()
    app$retomar(x); avisar("Avance recuperado. Revisa los pasos marcados con aviso.")
  }
  observeEvent(input$avance, {
    en_espera(input$avance$datapath)
    if (is.null(rv$crudo)) return()
    if (length(rv$escalas) || length(rv$excl) || NROW(rv$corr))
      showModal(modalDialog(title = "¿Reemplazar tus decisiones?", "Las decisiones actuales se cambiarán por las del avance guardado.",
        footer = tagList(actionButton("avance_no", "Seguir con las actuales"), actionButton("avance_si", "Abrir avance", class = "btn-primary")), easyClose = FALSE))
    else abrir_avance()
  })
  observeEvent(input$avance_si, { removeModal(); abrir_avance() })
  observeEvent(input$avance_no, { removeModal(); en_espera(NULL) })
  output$avance_espera <- renderUI(if (!is.null(en_espera()) && is.null(rv$crudo)) aviso_ui("info", "Listo. Ahora sube el Excel de ese formulario."))
  observeEvent(input$portada_ejemplo, { app$ir(1); en_espera(NULL)
    proponer(list(ruta = normalizePath("ejemplo/formulario_ejemplo.xlsx"), nombre = "formulario_ejemplo.xlsx", hoja = 1, ejemplo = TRUE)) })
  observeEvent(input$usar_ejemplo, { en_espera(NULL)
    proponer(list(ruta = normalizePath("ejemplo/formulario_ejemplo.xlsx"), nombre = "formulario_ejemplo.xlsx", hoja = 1, ejemplo = TRUE)) })
  proponer <- function(p) {
    pendiente(p)
    if (length(rv$escalas) || length(rv$excl) || NROW(rv$corr))
      showModal(modalDialog(title = "¿Reemplazar el formulario?", "Se perderán las decisiones de limpieza que hiciste con el archivo actual.",
        footer = tagList(modalButton("Seguir con el actual"), actionButton("reemplazar", "Reemplazar", class = "btn-primary"))))
    else leer(p, p$hoja)
  }
  observeEvent(input$archivo, proponer(list(ruta = input$archivo$datapath, nombre = input$archivo$name, hoja = 1)))
  observeEvent(input$reemplazar, { removeModal(); leer(pendiente(), pendiente()$hoja) })
  output$elegir_hoja <- renderUI({
    req(rv$ruta, !grepl("csv$", rv$archivo, ignore.case = TRUE))
    h <- readxl::excel_sheets(rv$ruta); if (length(h) < 2) return(NULL)
    selectInput("hoja", "Hoja del archivo", h, selected = if (is.numeric(rv$hoja)) h[rv$hoja] else rv$hoja, selectize = FALSE)
  })
  observeEvent(input$hoja, {
    h <- readxl::excel_sheets(rv$ruta); actual <- if (is.numeric(rv$hoja)) h[rv$hoja] else rv$hoja
    if (input$hoja %in% h && input$hoja != actual) proponer(list(ruta = rv$ruta, nombre = rv$archivo, hoja = input$hoja))
  }, ignoreInit = TRUE)
  output$resumen_carga <- renderUI({
    if (is.null(rv$crudo)) return(card(card_header("Al terminar tendrás"), card_body(tags$ul(class = "mb-0 ps-3",
      lapply(list(c("Tu base limpia", "lista para SPSS, JASP, jamovi o R."), c("Un libro de códigos", "con el nombre original y nuevo de cada variable y el número de cada respuesta."),
                  c("La lista de casos excluidos", "con el motivo de cada uno."), c("La tabla de participantes", "en Word y formato APA 7."),
                  c("Un script de R", "que repite toda la limpieza.")), function(x) tags$li(class = "mb-2", strong(x[1]), " ", x[2]))),
      p(class = "text-secondary mb-0", "Son 8 pasos. Puedes volver a cualquiera sin perder lo que hiciste."))))
    r <- resumen_formulario(rv$crudo)
    caja <- function(t, v) div(span(t), strong(v))
    tagList(
      if (app$ejemplo()) aviso_ui("info", strong("Estás practicando con datos ficticios."), " Las dos escalas son Estrés en los estudios (8 ítems; el 3 y el 6 son inversos) y Apoyo percibido (6 ítems)."),
      div(class = "cifras", caja("Casos", r$n_casos), caja("Columnas", r$n_columnas),
              caja("Celdas vacías", sum(r$vacios$vacios)), caja("Filas idénticas", r$n_duplicados_exactos)),
      if (r$n_duplicados_exactos > 0) div(class = "mt-3", aviso_ui("warning", paste("Hay", cuantos(r$n_duplicados_exactos, "fila idéntica a otra. Puedes excluirla en el paso 3.", "filas idénticas a otras. Puedes excluirlas en el paso 3.")))),
      card(class = "mt-3", card_header("Primeras respuestas"), card_body(DT::DTOutput("vista_cruda"))))
  })
  output$vista_cruda <- DT::renderDT({ req(rv$crudo); d <- utils::head(rv$crudo, 20)
    d[] <- lapply(d, function(v) if (inherits(v, c("POSIXt", "Date"))) format(v, "%d/%m/%Y") else v); names(d) <- corto(names(d), 45); tabla_dt(d, 5) }, server = FALSE)
}

ETIQ_TIPO <- c("Consentimiento" = "consentimiento", "Dato del participante" = "sociodemografica", "Ítem de escala" = "item", "Eliminar" = "eliminar")

paso2_ui <- function() tagList(
  encabezado(2, "Ya hicimos una propuesta: revísala y corrige lo que haga falta. Las columnas marcadas como Eliminar no estarán en la base final, pero quedan registradas en el libro de códigos."),
  uiOutput("problemas_cols"),
  card(card_body(uiOutput("tabla_cols"))),
  card(card_header("Cambiar varias columnas a la vez"), card_body(uiOutput("cambio_masivo"))))

paso2_server <- function(input, output, session, app) {
  rv <- app$rv
  output$problemas_cols <- renderUI({
    req(rv$crudo); co <- app$columnas(); r <- app$res3(); n <- table(factor(co$tipo, ETIQ_TIPO))
    malos <- co$nuevo[co$tipo != "item" & !grepl("^[[:alpha:]][[:alnum:]_.]*$", co$nuevo)]
    tagList(lista_avisos("danger", if (!is.null(r$error)) strsplit(r$error, "\n")[[1]]),
      lista_avisos("warning", if (length(malos)) paste0("Usa nombres sin espacios que empiecen con una letra: ", paste(malos, collapse = ", "))),
      p(paste(names(ETIQ_TIPO), n, sep = ": ", collapse = "  \u00b7  ")))
  })
  output$cambio_masivo <- renderUI({
    req(rv$crudo); op <- stats::setNames(seq_along(names(rv$crudo)), paste0(seq_along(names(rv$crudo)), " | ", corto(names(rv$crudo), 70)))
    layout_columns(col_widths = breakpoints(sm = c(6, 6, 6, 6), xl = c(4, 4, 2, 2)), class = "align-items-end",
      selectInput("desde_col", "Desde", op, selectize = FALSE), selectInput("hasta_col", "Hasta", op, selectize = FALSE),
      selectInput("tipo_masivo", "Tipo", ETIQ_TIPO, selected = "item", selectize = FALSE),
      div(class = "mb-3", actionButton("aplicar_masivo", "Aplicar", class = "btn-outline-primary")))
  })
  observeEvent(input$aplicar_masivo, {
    a <- as.integer(input$desde_col); b <- as.integer(input$hasta_col)
    if (a > b) return(avisar("La primera columna debe estar antes que la última.", "error"))
    for (i in a:b) updateSelectInput(session, paste0("tipo_", rv$version, "_", i), selected = input$tipo_masivo)
    avisar(paste(b - a + 1, "columnas actualizadas."))
  })
  output$tabla_cols <- renderUI({
    req(rv$crudo); co <- rv$cols; v <- rv$version; d <- rv$crudo
    ej <- vapply(d, function(x) corto(paste(utils::head(unique(as.character(x[!es_vacio(x)])), 3), collapse = " | "), 60), "")
    div(class = "desplaza", tags$table(class = "tabla-ed",
      tags$thead(tags$tr(tags$th("N.º"), tags$th("Pregunta original"), tags$th("Ejemplos"), tags$th(style = "width:230px", "Tipo"), tags$th(style = "width:240px", "Nombre nuevo"))),
      tags$tbody(lapply(seq_len(nrow(co)), function(i) {
        t <- paste0("tipo_", v, "_", i)
        tags$tr(tags$td(i), tags$td(co$original[i]), tags$td(class = "text-secondary small", ej[i]),
          tags$td(selectInput(t, NULL, ETIQ_TIPO, co$tipo[i], selectize = FALSE)),
          tags$td(conditionalPanel(sprintf("input['%s'] != 'item'", t), textInput(paste0("nom_", v, "_", i), NULL, co$nuevo[i])),
                  conditionalPanel(sprintf("input['%s'] == 'item'", t), span(class = "text-secondary small", "Recibirá su nombre en el paso 4"))))
      }))))
  })
}
