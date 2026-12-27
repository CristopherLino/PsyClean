# ============================================================================
# PsyClean 3.0 - Limpieza de formularios para investigación en psicología
# ============================================================================
# Abrir:  shiny::runApp("PsiClean 3.0")
# Shiny carga solo los archivos de la carpeta R/:
#   01_ a 09_   motor de limpieza (funciona sin la app)
#   paso_*      pantallas

library(shiny)
library(bslib)
options(shiny.maxRequestSize = 30 * 1024^2)

ui <- page_sidebar(
  title = div(class = "d-flex justify-content-between align-items-center w-100",
              tags$button(type = "button", class = "marca", title = "Ir a la portada", onclick = "psi('ir_inicio',{})", "PsyClean", tags$small("Limpieza de datos para investigación en psicología")), uiOutput("contador", inline = TRUE)),
  window_title = "PsyClean", lang = "es", fillable = FALSE,
  theme = bs_theme(version = 5, primary = "#1F4E5F", success = "#2B7355", warning = "#96600F",
                   "border-radius" = "0.5rem", "font-size-base" = "0.95rem", "btn-padding-y" = ".45rem", "btn-padding-x" = "1rem"),
  sidebar = sidebar(width = 265, open = list(mobile = "closed"), uiOutput("menu"), uiOutput("guardar_ui")),
  tags$head(tags$link(rel = "stylesheet", href = "psiclean.css"), tags$script(src = "psiclean.js")),
  useBusyIndicators(),
  div(id = "desconectado", role = "alertdialog", div(h2(class = "h5", "Se perdió la conexión"),
    p("Vuelve a abrir la app y sube tu Excel. Si guardaste tu avance, súbelo también para continuar donde estabas."),
    tags$button(class = "btn btn-primary", onclick = "location.reload()", "Volver a abrir"))),
  navset_hidden(id = "pasos", nav_panel_hidden("p0", portada_ui()),
    nav_panel_hidden("p1", paso1_ui()), nav_panel_hidden("p2", paso2_ui()),
    nav_panel_hidden("p3", paso3_ui()), nav_panel_hidden("p4", paso4_ui()),
    nav_panel_hidden("p5", paso5_ui()), nav_panel_hidden("p6", paso6_ui()),
    nav_panel_hidden("p7", paso7_ui()), nav_panel_hidden("p8", paso8_ui())),
  div(class = "barra", uiOutput("ir_atras"), uiOutput("ir_adelante"))
)

server <- function(input, output, session) {
  app <- crear_estado(input, session)
  navegacion(input, output, session, app)
  avance_server(input, output, session, app)
  portada_server(input, output, session, app)
  paso1_server(input, output, session, app)
  paso2_server(input, output, session, app)
  paso3_server(input, output, session, app)
  paso4_server(input, output, session, app)
  paso5_server(input, output, session, app)
  paso6_server(input, output, session, app)
  paso7_server(input, output, session, app)
  paso8_server(input, output, session, app)
}

shinyApp(ui, server)
