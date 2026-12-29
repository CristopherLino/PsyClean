# ============================================================================
# ESTADO COMPARTIDO, NAVEGACIÓN Y ELEMENTOS COMUNES
# ============================================================================
# app$rv guarda las decisiones del usuario. Todo se refiere a las preguntas por
# su TEXTO ORIGINAL: así, cambiar un nombre en un paso anterior no rompe nada.

PASOS <- c("Cargar", "Clasificar columnas", "Participantes", "Escalas", "Codificar", "Calidad", "Puntajes", "Exportar")
TITULOS <- c("Sube tus respuestas", "Clasifica las columnas", "Prepara a los participantes", "Arma tus escalas", "Convierte respuestas en números",
             "Revisa la calidad de las respuestas", "Calcula los puntajes", "Descarga tus resultados")

# Botón que envía datos al servidor: accion("mover", list(i = 1), "Subir")
accion <- function(id, datos, ..., class = "btn btn-sm btn-outline-primary", titulo = NULL, disabled = FALSE) {
  tags$button(type = "button", class = class, title = titulo, `aria-label` = titulo, disabled = if (disabled) NA,
              onclick = sprintf("psi('%s',%s)", id, jsonlite::toJSON(datos, auto_unbox = TRUE)), ...)
}
aviso_ui <- function(tipo, ...) div(class = paste0("alert alert-", tipo, " py-2 px-3 mb-3"), role = "status", ...)
lista_avisos <- function(tipo, x) if (length(x)) aviso_ui(tipo, if (length(x) == 1) x else tags$ul(class = "mb-0 ps-3", lapply(x, tags$li)))
# Contenido fijo que aparece cuando ya hay escalas. No se usa renderUI porque, al
# redibujarse, devolvería los controles a un estado anterior.
si_hay_escalas <- function(...) tagList(
  conditionalPanel("!output.hay_escalas", aviso_ui("info", "Primero crea una escala en el paso 4.")),
  conditionalPanel("output.hay_escalas", ...))
encabezado <- function(n, texto) tagList(h1(class = "titulo-paso", id = paste0("titulo-", n), tabindex = "-1", TITULOS[n]), p(class = "bajada", texto), ayuda_paso(n))
corto <- function(x, n = 90) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)
# "EST1 · Me siento sobrepasado": quita la numeración que ya trae la pregunta
rotulo_item <- function(e, it) paste0(e$prefijo, seq_along(it), " \u00b7 ", sub("^\\s*[0-9]+\\s*[.):-]+\\s*", "", it))
avisar <- function(texto, tipo = "message") showNotification(texto, type = tipo, duration = if (tipo == "error") 10 else 4)
tabla_simple <- function(d, ...) tags$div(class = "table-responsive", tags$table(class = "table table-sm mb-0", ...,
  tags$thead(tags$tr(lapply(names(d), tags$th))),
  tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d, function(col) tags$td(if (is.na(col[i])) "" else as.character(col[i]))))))))
tabla_dt <- function(d, filas = 10) DT::datatable(d, rownames = FALSE, selection = "none", options = list(
  scrollX = TRUE, pageLength = filas, dom = "tip", language = list(info = "_START_ a _END_ de _TOTAL_", infoEmpty = "Sin datos", emptyTable = "Sin datos",
  paginate = list(previous = "Anterior", `next` = "Siguiente"))))

crear_estado <- function(input, session) {
  app <- new.env(parent = emptyenv())
  rv <- reactiveValues(crudo = NULL, archivo = NULL, ruta = NULL, hoja = 1, version = 0, cols = NULL, visitados = integer(), paso = 1,
                       edad = NULL, corr = NULL, excl = list(), escalas = list(), puntajes = list(), orden = list(), como_cat = character(),
                       calidad = list(invariables = FALSE, n = NULL, mahalanobis = FALSE, p = .001, cons_inv = NULL, cons_ati = NULL))
  app$rv <- rv
  # Número de escalas: solo avisa cuando cambia, para no redibujar pantallas con cada edición
  app$n_escalas <- reactiveVal(0L)
  observe(app$n_escalas(length(rv$escalas)), priority = 100)

  app$ejemplo <- reactiveVal(FALSE)
  app$guardado <- reactiveVal(NULL)       # estado en el último guardado o carga
  app$foto <- function() stats::setNames(lapply(CAMPOS_AVANCE, function(k) if (k == "cols") app$columnas() else rv[[k]]), CAMPOS_AVANCE)
  # Retoma un avance guardado. rv$version cambia para que se redibujen los controles.
  app$retomar <- function(x) {
    rv$version <- rv$version + 1
    for (k in CAMPOS_AVANCE) rv[[k]] <- x[[k]]
    app$guardado(NULL)
  }
  app$cargar <- function(df, archivo, ruta, hoja, ejemplo = FALSE) {
    app$ejemplo(ejemplo); app$guardado(NULL)
    s <- sugerir_clasificacion(df)
    rv$version <- rv$version + 1
    rv$crudo <- df; rv$archivo <- archivo; rv$ruta <- ruta; rv$hoja <- hoja; rv$cols <- s
    e <- which(s$tipo == "sociodemografica" & grepl("^Edad", s$nuevo))
    rv$edad <- if (length(e)) s$original[e[1]]
    rv$corr <- data.frame(col = character(), original = character(), final = character())
    rv$excl <- list(); rv$escalas <- list(); rv$puntajes <- list(); rv$orden <- list(); rv$como_cat <- character(); rv$visitados <- 1L
    rv$calidad <- list(invariables = FALSE, n = NULL, mahalanobis = FALSE, p = .001, cons_inv = NULL, cons_ati = NULL)
  }

  # Tabla de columnas con lo que el usuario editó en el paso 2
  leidas <- debounce(reactive({
    co <- rv$cols; v <- rv$version
    if (is.null(co)) return(NULL)
    for (i in seq_len(nrow(co))) {
      t <- input[[paste0("tipo_", v, "_", i)]]; n <- input[[paste0("nom_", v, "_", i)]]
      if (!is.null(t)) co$tipo[i] <- t
      if (!is.null(n)) co$nuevo[i] <- trimws(n)
    }
    co
  }), 300)
  app$columnas <- reactive({
    x <- leidas()
    if (is.null(x) || !identical(x$original, names(rv$crudo))) rv$cols else x
  })

  app$codigos <- function(e) {
    if (identical(e$inicio, "original")) numero_alternativa(normalizar_texto(e$alternativas))
    else as.numeric(e$inicio) + seq_along(e$alternativas) - 1
  }
  app$items_validos <- function(e) { co <- app$columnas(); co$original[co$tipo == "item" & co$original %in% e$items] }
  # Escalas que no se pueden codificar hasta que el usuario decida
  app$pendiente <- function(e) isTRUE(e$sospecha) || (isTRUE(e$por_item) && !isTRUE(e$confirmado))
  app$a_motor <- function(e) {
    it <- app$items_validos(e)
    if (isTRUE(e$por_item)) return(c(list(nombre = e$nombre, prefijo = e$prefijo, items = it, inversos = which(it %in% e$inversos)), grupos_a_motor(e, it)))
    c(list(nombre = e$nombre, prefijo = e$prefijo, items = it, alternativas = e$alternativas, codigos = app$codigos(e), inversos = which(it %in% e$inversos)),
      if (NROW(e$uniones)) list(uniones = e$uniones),
      if (isTRUE(e$sospecha)) list(pendiente = "parece que cada ítem tiene sus propias alternativas. Indica en el paso 5 si es así."))
  }
  # Texto original -> nombre que usa el motor
  app$nombre <- function(orig, con_escalas = TRUE) {
    co <- app$columnas(); r <- ifelse(co$tipo == "item", co$original, co$nuevo)
    if (con_escalas) for (e in lapply(rv$escalas, app$a_motor)) if (length(e$items)) r[match(e$items, co$original)] <- nombres_items(e)
    r[match(orig, co$original)]
  }
  # hasta = 3 (participantes), 5 (codificación), 6 (calidad), 7 (todo)
  app$config <- function(hasta = 7, excl = rv$excl) {
    co <- app$columnas(); esc <- hasta >= 5
    limpiables <- co$original[co$tipo != "item"]
    cr <- rv$corr[rv$corr$col %in% limpiables, ]
    q <- rv$calidad
    list(columnas = co[c("original", "nuevo", "tipo")],
         edad = if (!is.null(rv$edad) && rv$edad %in% limpiables) app$nombre(rv$edad),
         correcciones = data.frame(variable = app$nombre(cr$col), original = cr$original, final = cr$final),
         exclusiones = lapply(excl, function(x) { x$variable <- app$nombre(x$variable, esc); x }),
         escalas = if (esc) lapply(rv$escalas, app$a_motor) else list(),
         calidad = if (hasta >= 6) list(invariables = q$invariables, n_invariables = min(q$n %||% length(rv$escalas), length(rv$escalas)),
                                       mahalanobis = q$mahalanobis, p = q$p, conservar_ids = as.integer(c(q$cons_inv, q$cons_ati))) else list(),
         puntajes = if (hasta >= 7) lapply(rv$puntajes, function(s) {
           validos <- unlist(lapply(rv$escalas, app$items_validos))
           s$items <- app$nombre(s$items[s$items %in% validos]); s[intersect(c("nombre", "items", "metodo", "max_vacios", "si_falta"), names(s))] }) else list())
  }
  app$correr <- function(cfg) tryCatch(ejecutar_limpieza(rv$crudo, cfg), error = function(e) {
    # Los mensajes del motor no llevan llamada; lo demás es un error no previsto
    if (is.null(conditionCall(e))) return(list(error = conditionMessage(e)))
    message("PsyClean: ", conditionMessage(e))
    list(error = "Algo no salió como esperábamos con esta combinación de opciones. Deshaz tu último cambio e inténtalo de nuevo.")
  })
  app$res3 <- reactive({ req(rv$crudo); app$correr(app$config(3)) })
  app$res5 <- reactive({ req(rv$crudo); app$correr(app$config(5)) })
  app$res <- reactive({ req(rv$crudo); app$correr(app$config(7)) })

  # "pendiente", "listo" o "aviso", con una frase corta
  app$estado <- reactive({
    st <- function(e, t = "") list(e = e, t = t)
    if (is.null(rv$crudo)) return(rep(list(st("pendiente")), 8))
    v <- rv$visitados; ve <- function(i) i %in% v
    co <- app$columnas(); r3 <- app$res3()
    consent <- co$original[co$tipo == "consentimiento"]
    usados <- unlist(lapply(rv$excl, `[[`, "variable"))
    n_esc <- length(rv$escalas)
    r5 <- if (n_esc) app$res5()
    sin_conf <- sum(!vapply(rv$escalas, function(e) isTRUE(e$confirmado), logical(1)))
    sueltos <- sum(co$tipo == "item") - length(unlist(lapply(rv$escalas, app$items_validos)))
    rf <- if (ve(8)) app$res()
    list(
      st("listo", paste(nrow(rv$crudo), "casos")),
      if (!ve(2)) st("pendiente") else if (!is.null(r3$error)) st("aviso", "Revisa los nombres") else st("listo"),
      if (!ve(3)) st("pendiente") else if (length(setdiff(consent, usados))) st("aviso", "Consentimiento sin filtrar") else st("listo"),
      if (!ve(4)) st("pendiente") else if (!n_esc) st(if (sueltos) "aviso" else "listo", if (sueltos) "Sin escalas" else "") else if (sueltos > 0) st("aviso", paste(sueltos, "ítems sin escala")) else st("listo", paste(n_esc, if (n_esc == 1) "escala" else "escalas")),
      if (!ve(5) || !n_esc) st("pendiente") else if (any(vapply(rv$escalas, app$pendiente, logical(1)))) st("aviso", "Falta confirmar alternativas") else if (!is.null(r5$error)) st("aviso", "Hay algo por corregir") else if (sin_conf) st("aviso", "Falta confirmar el orden") else if (nrow(r5$no_reconocidas)) st("aviso", "Respuestas no reconocidas") else st("listo"),
      if (!ve(6) || !n_esc) st("pendiente") else st("listo"),
      if (!ve(7) || !n_esc) st("pendiente") else if (!length(rv$puntajes)) st("aviso", "Sin puntajes") else st("listo", paste(length(rv$puntajes), if (length(rv$puntajes) == 1) "puntaje" else "puntajes")),
      if (is.null(rf)) st("pendiente") else if (!is.null(rf$error)) st("aviso", "No se puede exportar aún") else st("listo"))
  })
  app$ir <- function(i) {
    if (i > 1 && is.null(rv$crudo)) return()
    rv$paso <- i; rv$visitados <- union(rv$visitados, i)
    nav_select("pasos", paste0("p", i), session = session)
    session$sendCustomMessage("arriba", list(paso = i))
  }
  app
}

navegacion <- function(input, output, session, app) {
  rv <- app$rv
  output$hay_escalas <- reactive(app$n_escalas() > 0); outputOptions(output, "hay_escalas", suspendWhenHidden = FALSE)
  output$menu <- renderUI({
    es <- app$estado()
    tags$nav(class = "pasos", `aria-label` = "Pasos", lapply(seq_along(PASOS), function(i) {
      e <- es[[i]]
      tags$button(type = "button", class = paste("paso", e$e, if (rv$paso == i) "actual"), disabled = if (i > 1 && is.null(rv$crudo)) NA,
                  `aria-current` = if (rv$paso == i) "step", onclick = sprintf("psi('ir_paso',{i:%d})", i),
                  span(class = "num", switch(e$e, listo = "\u2713", aviso = "!", i)),
                  span(PASOS[i], if (nzchar(e$t)) tags$small(e$t)))
    }))
  })
  observeEvent(input$ir_paso, app$ir(input$ir_paso$i))
  output$ir_atras <- renderUI(if (rv$paso > 1) accion("ir_paso", list(i = rv$paso - 1), "\u2190 Anterior", class = "btn btn-outline-primary"))
  output$ir_adelante <- renderUI(if (rv$paso < 8) accion("ir_paso", list(i = rv$paso + 1), paste("Siguiente:", PASOS[rv$paso + 1], "\u2192"),
                                                       class = "btn btn-primary", disabled = is.null(rv$crudo)))
  # La portada oculta el menú y la barra: deben estar listos al entrar al paso 1
  for (o in c("menu", "ir_atras", "ir_adelante")) outputOptions(output, o, suspendWhenHidden = FALSE)
  output$contador <- renderUI({
    req(rv$crudo); r <- app$res(); if (!is.null(r$error)) r <- app$res3()
    if (!is.null(r$error)) return(span(class = "contador", paste(nrow(rv$crudo), "casos")))
    ini <- nrow(rv$crudo); fin <- nrow(r$datos)
    span(class = "contador", if (fin == ini) paste(ini, "casos") else tagList(paste0(ini, " casos \u2192 quedan "), tags$b(fin)))
  })
}

# Botones para guardar el avance, bajo la lista de pasos
avance_server <- function(input, output, session, app) {
  rv <- app$rv
  output$guardar_ui <- renderUI({
    req(rv$crudo)
    div(class = "border-top pt-3 mt-2", downloadButton("bajar_avance", "Guardar avance", class = "btn-outline-primary w-100"),
        p(class = "small text-secondary mt-2 mb-0", "Descarga un archivo con tus decisiones para continuar otro día. No incluye tu base: guarda también tu Excel."))
  })
  output$bajar_avance <- downloadHandler(function() paste0("avance_", tools::file_path_sans_ext(rv$archivo), ".json"), function(file) {
    f <- app$foto(); avance_a_json(f, file); app$guardado(f)
  }, contentType = "application/json")
  # Hay trabajo por guardar si existen decisiones distintas de las últimas guardadas
  observe({
    hay <- !is.null(rv$crudo) && !app$ejemplo() && (length(rv$excl) || length(rv$escalas) || NROW(rv$corr)) && !identical(app$foto(), app$guardado())
    session$sendCustomMessage("pendiente", list(si = isTRUE(as.logical(hay))))
  })
}
