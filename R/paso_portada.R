# ============================================================================
# PORTADA
# ============================================================================
portada_ui <- function() {
  punto <- function(t, d) tags$li(strong(t), " ", d)
  fila <- function(q, a, b) tags$tr(tags$th(scope = "row", q), tags$td(class = "antes", a), tags$td(class = "despues", b))
  div(class = "portada",
    div(class = "portada-inicio",
      div(h1(id = "titulo-0", tabindex = "-1", "PsyClean"),
        p(class = "portada-lema", "Limpia los datos de tu investigación en psicología, paso a paso"),
        p("Sube las respuestas de tu Google Forms y obtén una base lista para analizar, sin escribir código."),
        uiOutput("portada_botones")),
      tags$table(class = "portada-muestra", tags$caption("Un ejemplo de lo que hace"),
        tags$thead(tags$tr(tags$th(scope = "col", "Pregunta"), tags$th(scope = "col", "Respuesta"), tags$th(scope = "col", "Base limpia"))),
        tags$tbody(fila("Edad", "20 años", "20"), fila("Carrera", "psicologia", "Psicología"), fila("Ítem 1", "Casi siempre", "4"), fila("Ítem 2, inverso", "Siempre", "1")))),
    div(class = "portada-detalle",
      div(h2("¿Qué puedes hacer?"), tags$ul(
        punto("Preparar a tus participantes:", "corrige edades, unifica respuestas abiertas y aplica tus criterios de exclusión."),
        punto("Codificar tus escalas:", "convierte las respuestas en números, invierte ítems y calcula puntajes por dimensión."),
        punto("Revisar la calidad:", "identifica respuestas invariables y casos atípicos."),
        punto("Sustentar tu procedimiento:", "cada decisión queda registrada."))),
      div(h2("¿Qué obtienes?"), p("Tu base limpia, un libro de códigos, la lista de casos excluidos, la tabla de participantes en formato APA 7 y un script de R que repite todo el proceso."),
        h2("Tú decides"), p("PsyClean propone y tú confirmas. Nadie se excluye sin tu aprobación y tu archivo original no se modifica."),
        h2("Cuida los datos personales"), p("Si abres PsyClean desde un enlace, tu archivo se procesa en un servidor en internet. Quita antes nombres, correos, documentos de identidad y teléfonos.")),
      div(h2("Antes de empezar, ten a la mano"), tags$ol(
        tags$li("El Excel de respuestas, tal como lo descargas de Google Forms."),
        tags$li("El manual de cada instrumento: ítems inversos, dimensiones y forma de puntuar."),
        tags$li("Los criterios de inclusión y exclusión de tu estudio.")))),
    tags$footer(p("Desarrollado por Mg. Cristopher Junior Lino-Cruz \u00b7 Versión 3.0"),
      p(strong("Cómo citar: "), "Lino-Cruz, C. J. (2026). ", tags$em("PsyClean"), " (Versión 3.0) [Aplicación Shiny]. ", tags$a(href = "https://cristopherlino17-psyclean.share.connect.posit.cloud/", "https://cristopherlino17-psyclean.share.connect.posit.cloud/"))))
}

portada_server <- function(input, output, session, app) {
  rv <- app$rv
  output$portada_botones <- renderUI(div(class = "d-flex flex-wrap gap-2",
    accion("ir_paso", list(i = rv$paso), if (is.null(rv$crudo)) "Empezar" else "Continuar con mi base", class = "btn btn-primary btn-lg"),
    if (is.null(rv$crudo)) actionButton("portada_ejemplo", "Probar con datos de ejemplo", class = "btn-outline-primary btn-lg")))
  observeEvent(input$ir_inicio, { nav_select("pasos", "p0", session = session); session$sendCustomMessage("arriba", list(paso = 0)) })
}
