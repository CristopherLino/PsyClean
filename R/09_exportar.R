# ============================================================================
# PsyClean 3.0 - LIBRO DE CÓDIGOS Y EXPORTACIÓN
# ============================================================================

# Lista de tablas; cada una es una hoja del Excel
libro_codigos <- function(resultado) {
  cf <- resultado$config; co <- cf$columnas
  co$escala <- NA_character_; co$inverso <- NA_character_; co$final <- co$nuevo
  for (e in cf$escalas) {
    i <- match(e$items, co$original)
    co$escala[i] <- e$nombre %||% e$prefijo
    co$final[i] <- nombres_items(e)
    co$inverso[i] <- ifelse(seq_along(e$items) %in% e$inversos, "Sí", "No")
  }
  fuera <- co$tipo %in% c("eliminar", "consentimiento") | (co$tipo == "item" & is.na(co$escala))
  tipo <- c(consentimiento = "Consentimiento", sociodemografica = "Sociodemográfica", item = "Ítem", eliminar = "Eliminada")[co$tipo]
  variables <- data.frame(
    `Nombre original` = co$original, `Nombre nuevo` = ifelse(fuera, "\u2013", co$final), Tipo = unname(tipo),
    Escala = ifelse(is.na(co$escala), "\u2013", co$escala), Inverso = ifelse(is.na(co$inverso), "\u2013", co$inverso),
    `En la base final` = ifelse(fuera, "No (eliminada)", "Sí"), check.names = FALSE, stringsAsFactors = FALSE)
  variables <- rbind(data.frame(`Nombre original` = "(creada por PsyClean)", `Nombre nuevo` = "ID",
                                Tipo = "Identificador: fila en el archivo original", Escala = "\u2013", Inverso = "\u2013",
                                `En la base final` = "Sí", check.names = FALSE), variables)

  # Cuando cada ítem tiene sus propias alternativas, se indica a qué ítems corresponden
  por_item <- any(vapply(cf$escalas, function(e) !is.null(e$grupos), logical(1)))
  alternativas <- unir(lapply(cf$escalas, function(e) {
    grupos <- e$grupos %||% list(list(items = seq_along(e$items), alternativas = e$alternativas, codigos = e$codigos))
    do.call(rbind, lapply(grupos, function(g) {
      d <- data.frame(Escala = e$nombre %||% e$prefijo, Prefijo = e$prefijo,
        `Ítems` = if (is.null(e$grupos)) "Todos" else paste0(e$prefijo, g$items, collapse = ", "), `Respuesta original` = g$alternativas, `Código` = g$codigos,
        `Código si es inverso` = if (any(e$inversos %in% g$items)) as.character(invertir_codigos(g$codigos, e$codigos)) else "\u2013",
        check.names = FALSE, stringsAsFactors = FALSE)
      if (por_item) d else d[-3]
    }))
  }), c("Escala", "Prefijo", if (por_item) "Ítems", "Respuesta original", "Código", "Código si es inverso"))

  ab <- resultado$respuestas_abiertas
  ed <- resultado$revision_edad
  if (!is.null(ed)) {
    ed <- ed[!is.na(ed$original), ]
    ed$final <- format_num(ed$edad)
    ed <- ed[is.na(ed$final) | ed$original != ed$final, ]
    if (nrow(ed)) {
      clave <- paste(ed$original, ed$final, sep = "\r")
      ab <- rbind(data.frame(Variable = cf$edad, Respuesta_original = ed$original[!duplicated(clave)],
                             Respuesta_final = ed$final[!duplicated(clave)],
                             Casos = as.integer(table(factor(clave, unique(clave))))), ab)
    }
  }
  ab <- unir(list(ab), c("Variable", "Respuesta_original", "Respuesta_final", "Casos"))
  ab$Respuesta_final[is.na(ab$Respuesta_final)] <- "(vacío)"
  names(ab) <- c("Variable", "Respuesta original", "Respuesta final", "Casos")

  puntajes <- unir(lapply(cf$puntajes, function(s) {
    inv <- unlist(lapply(cf$escalas, function(e) nombres_items(e)[e$inversos]))
    data.frame(Puntaje = s$nombre, Items = paste0(s$items, ifelse(s$items %in% inv, " (inverso)", ""), collapse = ", "),
               `N° de ítems` = length(s$items), `Cálculo` = if ((s$metodo %||% "suma") == "suma") "Suma" else "Promedio",
               `Vacíos permitidos` = s$max_vacios %||% 0, check.names = FALSE, stringsAsFactors = FALSE)
  }), c("Puntaje", "Items", "N° de ítems", "Cálculo", "Vacíos permitidos"))
  names(puntajes)[2] <- "Ítems"

  exclusiones <- resultado$resumen
  names(exclusiones) <- c("Criterio", "Casos excluidos", "Casos que quedan")
  salida <- list(Variables = variables, Alternativas = alternativas, `Respuestas abiertas` = ab,
                 Puntajes = puntajes, Exclusiones = exclusiones)
  if (NROW(resultado$vacios)) salida$`Ítems vacíos` <- stats::setNames(resultado$vacios, c("Puntaje", "ID", "Ítems que faltan", "Cuántos faltan", "Ítems del puntaje", "Decisión"))
  if (NROW(resultado$alternativas_unidas)) salida$`Alternativas unidas` <- resultado$alternativas_unidas
  if (nrow(resultado$no_reconocidas)) salida$`No reconocidas` <- resultado$no_reconocidas
  salida
}

unir <- function(lista, columnas) {
  lista <- Filter(function(d) !is.null(d) && nrow(d) > 0, lista)
  if (length(lista) == 0) return(as.data.frame(stats::setNames(rep(list(character()), length(columnas)), columnas), check.names = FALSE))
  do.call(rbind, lista)
}

# Excel con encabezado resaltado, filtros y texto ajustado
guardar_excel <- function(tablas, archivo) {
  if (is.data.frame(tablas)) tablas <- list(Datos = tablas)
  wb <- openxlsx::createWorkbook()
  cab <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1F4E5F", fontColour = "#FFFFFF", valign = "center", wrapText = TRUE)
  cuerpo <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  for (h in names(tablas)) {
    d <- tablas[[h]]
    openxlsx::addWorksheet(wb, h)
    openxlsx::writeData(wb, h, d, headerStyle = cab, withFilter = nrow(d) > 0)
    openxlsx::freezePane(wb, h, firstRow = TRUE)
    if (ncol(d) <= 10) {
      ancho <- vapply(seq_along(d), function(i) max(nchar(c(names(d)[i], as.character(d[[i]]))), na.rm = TRUE), numeric(1))
      openxlsx::setColWidths(wb, h, seq_along(d), pmin(pmax(ancho + 3, 12), 70))
      if (nrow(d)) openxlsx::addStyle(wb, h, cuerpo, rows = seq_len(nrow(d)) + 1, cols = seq_along(d), gridExpand = TRUE)
    }
  }
  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
  invisible(archivo)
}

# --- Tabla de participantes (APA 7) ---
# Número con pocos valores (p. ej., ciclo) -> categorías en orden numérico, para n y %
como_categoria <- function(x) if (is.numeric(x)) factor(format_num(x), levels = format_num(sort(unique(x)))) else x

tabla_participantes <- function(datos, variables, etiquetas = NULL) {
  f <- setdiff(variables, names(datos))
  if (length(f)) stop("Estas variables no están en la base: ", paste(f, collapse = ", "), call. = FALSE)
  unir(lapply(variables, function(v) {
    x <- datos[[v]]
    et <- if (v %in% names(etiquetas)) etiquetas[[v]] else gsub("_", " ", v)
    if (is.numeric(x) && any(!is.na(x)) && length(unique(stats::na.omit(x))) > 2) {
      filas <- data.frame(Caracteristica = c("M (DE)", "Rango"),
        n = c(sprintf("%.2f (%.2f)", mean(x, na.rm = TRUE), stats::sd(x, na.rm = TRUE)),
              paste0(format_num(min(x, na.rm = TRUE)), "\u2013", format_num(max(x, na.rm = TRUE)))), pct = "", nivel = 2)
      if (anyNA(x)) filas <- rbind(filas, data.frame(Caracteristica = "No responde", n = as.character(sum(is.na(x))),
                                                     pct = sprintf("%.1f", mean(is.na(x)) * 100), nivel = 2))
    } else {
      y <- as.character(x); y[es_vacio(y)] <- NA
      t <- if (is.factor(x)) table(x) else table(y)
      n <- c(as.integer(t), if (anyNA(y)) sum(is.na(y)))
      filas <- data.frame(Caracteristica = c(names(t), if (anyNA(y)) "No responde"), n = as.character(n),
                          pct = sprintf("%.1f", n / length(y) * 100), nivel = rep(2, length(n)))
    }
    rbind(data.frame(Caracteristica = et, n = "", pct = "", nivel = 1), filas)
  }), c("Caracteristica", "n", "pct", "nivel"))
}

guardar_tabla_participantes <- function(datos, variables, archivo, etiquetas = NULL, numero = 1,
                                        titulo = "Características sociodemográficas de los participantes") {
  t <- tabla_participantes(datos, variables, etiquetas)
  linea <- officer::fp_border(color = "black", width = 1)
  ft <- flextable::flextable(t, col_keys = c("Caracteristica", "n", "pct"))
  ft <- flextable::set_header_labels(ft, Caracteristica = "Característica", n = "n", pct = "%")
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft, part = "header", border = linea)
  ft <- flextable::hline_bottom(ft, part = "header", border = linea)
  ft <- flextable::hline_bottom(ft, part = "body", border = linea)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = 11, part = "all")
  ft <- flextable::italic(ft, j = c("n", "pct"), part = "header")
  ft <- flextable::padding(ft, i = which(t$nivel == 2), j = "Caracteristica", padding.left = 20)
  ft <- flextable::align(ft, j = c("n", "pct"), align = "center", part = "all")
  ft <- flextable::autofit(ft)
  tx <- function(...) officer::fp_text(font.family = "Times New Roman", font.size = 12, ...)
  it <- function(s) officer::ftext(s, tx(italic = TRUE)); no <- function(s) officer::ftext(s, tx())
  doc <- officer::read_docx()
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste("Tabla", numero), tx(bold = TRUE))))
  doc <- officer::body_add_fpar(doc, officer::fpar(it(titulo)))
  doc <- flextable::body_add_flextable(doc, ft, align = "left")
  nota <- list(it("Nota. "), it("N"), no(paste0(" = ", nrow(datos), ".")))
  if (any(t$Caracteristica == "M (DE)")) nota <- c(nota, list(no(" "), it("M"), no(" = media; "), it("DE"), no(" = desviación estándar.")))
  doc <- officer::body_add_fpar(doc, do.call(officer::fpar, nota))
  print(doc, target = archivo)
  invisible(archivo)
}

# --- Script reproducible ---
# Un solo archivo .R con la configuración y las funciones: no necesita la app.
generar_script <- function(config, archivo_datos, salida, carpeta_motor = "R", hoja = 1) {
  motor <- list.files(carpeta_motor, pattern = "^[0-9]{2}_.*\\.R$", full.names = TRUE)
  if (length(motor) == 0) stop("No se encontraron las funciones del motor.", call. = FALSE)
  codigo <- unlist(lapply(sort(motor), readLines, encoding = "UTF-8", warn = FALSE))
  receta <- deparse(config, width.cutoff = 100, control = c("keepNA", "keepInteger", "niceNames", "showAttributes"))
  txt <- c(
    "# ============================================================================",
    "# LIMPIEZA DE DATOS REPRODUCIBLE - generado por PsyClean 3.0",
    "# ============================================================================",
    "# Coloca este script en la misma carpeta que tu archivo de datos y ejecútalo.",
    "# Paquetes: readxl, openxlsx, stringi, stringdist, jsonlite",
    "",
    paste0("archivo_datos <- ", encodeString(archivo_datos, quote = "\"")),
    "",
    "# --- 1. Decisiones de limpieza ----",
    paste0("config <- ", receta[1]), receta[-1],
    "",
    "# --- 2. Funciones de PsyClean (no necesitas modificarlas) ----",
    codigo,
    "",
    "# --- 3. Ejecutar y guardar ----",
    paste0("datos_crudos <- leer_formulario(archivo_datos, hoja = ", if (is.character(hoja)) encodeString(hoja, quote = "\"") else hoja, ")"),
    "resultado <- ejecutar_limpieza(datos_crudos, config)",
    "guardar_excel(resultado$datos, \"df_final.xlsx\")",
    "guardar_excel(resultado$excluidos, \"casos_excluidos.xlsx\")",
    "guardar_excel(libro_codigos(resultado), \"libro_de_codigos.xlsx\")",
    "print(resultado$resumen)",
    "if (length(resultado$avisos)) message(paste(resultado$avisos, collapse = \"\\n\"))")
  con <- file(salida, open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(txt), con, useBytes = TRUE)
  invisible(salida)
}
