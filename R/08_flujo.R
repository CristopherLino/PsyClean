# ============================================================================
# PsyClean 3.0 - FLUJO COMPLETO
# ============================================================================
# La configuración es una "receta". ejecutar_limpieza() parte SIEMPRE de los
# datos crudos, así que se puede cambiar cualquier paso sin arrastrar errores.
#
# config <- list(
#   columnas     = data.frame(original, nuevo, tipo),
#   edad         = "Edad",                      # variable a convertir en número
#   correcciones = data.frame(variable, original, final),
#   exclusiones  = list(...),                   # 04_exclusiones.R
#   escalas      = list(...),                   # 05_escalas.R
#   calidad      = list(invariables = FALSE, n_invariables = NULL,
#                       mahalanobis = FALSE, p = .001, conservar_ids = NULL),
#   puntajes     = list(...)                    # 07_puntajes.R
# )

config_vacia <- function(df) {
  s <- sugerir_clasificacion(df)
  list(columnas = s[c("original", "nuevo", "tipo")], edad = if ("Edad" %in% s$nuevo[s$tipo == "sociodemografica"]) "Edad",
       correcciones = data.frame(variable = character(), original = character(), final = character()),
       exclusiones = list(), escalas = list(),
       calidad = list(invariables = FALSE, mahalanobis = FALSE), puntajes = list())
}

# Devuelve los problemas de la configuración en lenguaje claro
validar_config <- function(df, config) {
  p <- character(); add <- function(...) p <<- c(p, paste0(...))
  co <- config$columnas
  if (!setequal(co$original, names(df)) || nrow(co) != ncol(df))
    return("Las columnas del archivo no coinciden con la configuración: revisa que sea el mismo formulario.")
  if (!all(co$tipo %in% TIPOS_COLUMNA)) add("Hay columnas con un tipo desconocido.")
  no_item <- co[co$tipo != "item", ]
  malos <- no_item$nuevo[es_vacio(no_item$nuevo)]
  if (length(malos)) add("Hay variables sin nombre nuevo.")
  punt <- unlist(lapply(config$puntajes, `[[`, "nombre"))
  p <- c(p, validar_escalas(config$escalas, co$original[co$tipo == "item"], c("ID", no_item$nuevo, punt)))
  if (length(p) == 0) p <- c(p, validar_puntajes(config$puntajes, unlist(lapply(config$escalas, nombres_items))))
  f <- setdiff(c(config$edad, config$correcciones$variable), no_item$nuevo)
  if (length(f)) add("Se intenta limpiar una variable que no existe: ", paste(f, collapse = ", "), ".")
  unique(p)
}

ejecutar_limpieza <- function(df, config) {
  problemas <- validar_config(df, config)
  if (length(problemas)) stop(paste(problemas, collapse = "\n"), call. = FALSE)
  co <- config$columnas[match(names(df), config$columnas$original), ]
  avisos <- character(); avisar <- function(...) avisos <<- c(avisos, paste0(...))
  ids <- attr(df, "fila_original") %||% (seq_len(nrow(df)) + 1L)

  # 1. Renombrar
  nuevos <- ifelse(co$tipo == "item", co$original, co$nuevo)
  for (e in config$escalas) nuevos[match(e$items, co$original)] <- nombres_items(e)
  datos <- stats::setNames(df, nuevos)
  datos <- cbind(ID = ids, datos)
  sueltos <- co$original[co$tipo == "item" & !co$original %in% unlist(lapply(config$escalas, `[[`, "items"))]
  if (length(sueltos)) avisar(cuantos(length(sueltos), "ítem no pertenece a ninguna escala y no está en la base final.", "ítems no pertenecen a ninguna escala y no están en la base final."))

  # 2. Edad y respuestas abiertas
  revision_edad <- NULL
  if (!is.null(config$edad)) {
    # Las edades corregidas a mano ("veinte" -> "20") se aplican antes de extraer el número
    cruda <- datos[[config$edad]]
    manual <- config$correcciones[config$correcciones$variable == config$edad, ]
    r <- limpiar_edad(if (nrow(manual)) aplicar_correcciones(cruda, manual) else cruda)
    r$original <- if (is.numeric(cruda)) format_num(cruda) else as.character(cruda)
    revision_edad <- cbind(ID = ids, r)
    datos[[config$edad]] <- r$edad
    n <- sum(!r$estado %in% c("ok", "vacía"))
    if (n) avisar(cuantos(n, "edad no se pudo interpretar y quedó vacía.", "edades no se pudieron interpretar y quedaron vacías."))
  }
  abiertas <- data.frame()
  for (v in setdiff(unique(config$correcciones$variable), config$edad)) {
    cr <- config$correcciones[config$correcciones$variable == v, ]
    antes <- as.character(datos[[v]])
    datos[[v]] <- aplicar_correcciones(datos[[v]], cr)
    cr <- cr[is.na(cr$final) | cr$original != cr$final, ]
    casos <- vapply(cr$original, function(o) sum(antes == o, na.rm = TRUE), integer(1))
    if (any(casos > 0)) abiertas <- rbind(abiertas, data.frame(Variable = v, Respuesta_original = cr$original,
                                          Respuesta_final = cr$final, Casos = casos, row.names = NULL)[casos > 0, ])
  }

  # 3. Criterios de exclusión
  ex <- aplicar_exclusiones(datos, config$exclusiones)
  datos <- ex$datos; excluidos <- ex$excluidos; resumen <- ex$resumen

  # 4. Codificación
  no_reconocidas <- data.frame(); unidas <- data.frame()
  for (e in config$escalas) {
    for (u in seq_len(NROW(e$uniones))) {
      casos_item <- vapply(nombres_items(e), function(i) sum(normalizar_texto(datos[[i]]) == normalizar_texto(e$uniones$original[u]), na.rm = TRUE), integer(1))
      if (any(casos_item > 0)) unidas <- rbind(unidas, data.frame(Escala = e$nombre %||% e$prefijo, `Respuesta original` = e$uniones$original[u],
        `Unida a` = e$uniones$final[u], Casos = sum(casos_item), `Ítems` = paste(names(casos_item)[casos_item > 0], collapse = ", "), check.names = FALSE, row.names = NULL))
    }
    r <- codificar_escala(datos, e)
    datos <- r$datos; no_reconocidas <- rbind(no_reconocidas, r$no_reconocidas)
  }
  if (nrow(no_reconocidas)) avisar(cuantos(sum(no_reconocidas$Casos), "respuesta no coincide con ninguna alternativa y quedó vacía.", "respuestas no coinciden con ninguna alternativa y quedaron vacías."))

  # 5. Calidad (antes de invertir)
  q <- config$calidad
  inst <- stats::setNames(lapply(config$escalas, nombres_items), vapply(config$escalas, `[[`, "", "prefijo"))
  quitar <- function(casos, paso) {
    casos <- casos[!casos$ID %in% q$conservar_ids, , drop = FALSE]
    excluidos <<- rbind(excluidos, casos[c("ID", "Motivo")])
    datos <<- datos[!datos$ID %in% casos$ID, , drop = FALSE]
    resumen <<- rbind(resumen, data.frame(Paso = paso, Excluidos = nrow(casos), Quedan = nrow(datos)))
  }
  atipicos <- NULL
  if (isTRUE(q$invariables) && length(inst))
    quitar(detectar_invariables(datos, inst, q$n_invariables %||% length(inst)), "Respuestas invariables")
  if (isTRUE(q$mahalanobis) && length(inst)) {
    atipicos <- detectar_atipicos(datos, unlist(inst, use.names = FALSE), q$p %||% .001)
    if (!is.null(atipicos$aviso)) avisar("Casos atípicos (Mahalanobis): ", atipicos$aviso)
    if (atipicos$sin_evaluar) avisar(cuantos(atipicos$sin_evaluar, "caso con ítems vacíos no se evaluó con Mahalanobis y se conserva.", "casos con ítems vacíos no se evaluaron con Mahalanobis y se conservan."))
    a <- atipicos$casos
    a$Motivo <- rep(paste0("Caso atípico (Mahalanobis, p < ", sub("^0", "", format(q$p %||% .001, scientific = FALSE)), ")"), nrow(a))
    quitar(a, "Casos atípicos (Mahalanobis)")
  }

  # 6. Invertir y puntuar
  for (e in config$escalas) datos <- invertir_items(datos, e)
  vacios <- NULL
  for (s in config$puntajes) datos[[s$nombre]] <- calcular_puntaje(datos, s)
  for (s in Filter(function(s) identical(s$si_falta, "excluir"), config$puntajes)) {
    d <- detalle_vacios(datos, s); d <- d[d$Decision == DECISIONES_VACIOS[["excluido"]], ]
    if (!NROW(d)) next
    vacios <- rbind(vacios, d); paso <- paste0("Sin puntaje en ", s$nombre, " por ítems vacíos")
    excluidos <- rbind(excluidos, data.frame(ID = d$ID, Motivo = paste0(paso, " (", d$Faltan, ")")))
    datos <- datos[!datos$ID %in% d$ID, , drop = FALSE]
    resumen <- rbind(resumen, data.frame(Paso = paso, Excluidos = nrow(d), Quedan = nrow(datos)))
  }
  for (s in config$puntajes) {
    vacios <- rbind(vacios, detalle_vacios(datos, s))
    n <- sum(is.na(datos[[s$nombre]]))
    if (n) avisar("El puntaje ", s$nombre, " quedó vacío en ", casos(n), " por ítems vacíos.")
  }

  # 7. Base final. Las columnas "eliminar" sirvieron para filtrar y se quitan aquí.
  finales <- c("ID", co$nuevo[co$tipo == "sociodemografica"], unlist(inst, use.names = FALSE),
               unlist(lapply(config$puntajes, `[[`, "nombre")))
  datos <- datos[, finales, drop = FALSE]
  rownames(datos) <- NULL; rownames(excluidos) <- NULL
  if (nrow(datos) == 0) avisar("Ningún caso cumple todos los criterios: revisa las exclusiones.")
  list(datos = datos, excluidos = excluidos, resumen = resumen, no_reconocidas = no_reconocidas, alternativas_unidas = unidas,
       revision_edad = revision_edad, respuestas_abiertas = abiertas, atipicos = atipicos, vacios = vacios,
       avisos = avisos, config = config)
}

# Texto para la sección Participantes
redactar_participantes <- function(resultado) {
  r <- resultado$resumen
  ini <- r$Quedan[1]; fin <- r$Quedan[nrow(r)]
  casos <- function(n) paste(n, if (n == 1) "caso" else "casos")
  e <- r[r$Excluidos > 0, ]
  if (nrow(e) == 0) return(paste0("La muestra estuvo conformada por ", fin, " participantes; no se excluyó ningún caso."))
  det <- paste0(e$Excluidos, " por \u201c", e$Paso, "\u201d")
  if (length(det) > 1) det <- paste(paste(det[-length(det)], collapse = "; "), det[length(det)], sep = " y ")
  paste0("De ", casos(ini), " iniciales, se excluyeron ", ini - fin, ": ", det,
         ". La muestra final quedó conformada por ", fin, " participantes.")
}

# Guardar y reutilizar la configuración (JSON: abrirla no ejecuta código)
guardar_config <- function(config, archivo) {
  config$version <- "3.0"
  jsonlite::write_json(config, archivo, dataframe = "columns", null = "null", digits = NA, pretty = TRUE)
}

leer_config <- function(archivo) {
  x <- tryCatch(jsonlite::read_json(archivo, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE),
                error = function(e) stop("El archivo de configuración no es válido.", call. = FALSE))
  if (!is.list(x) || is.null(x$columnas)) stop("El archivo de configuración no es válido.", call. = FALSE)
  tabla <- function(t, campos) {
    if (length(t) == 0 || length(t[[1]]) == 0) return(as.data.frame(stats::setNames(rep(list(character()), length(campos)), campos)))
    as.data.frame(t[campos], stringsAsFactors = FALSE)
  }
  x$columnas <- tabla(x$columnas, c("original", "nuevo", "tipo"))
  x$correcciones <- tabla(x$correcciones, c("variable", "original", "final"))
  x$escalas <- lapply(x$escalas, function(e) { if (length(e$uniones)) e$uniones <- tabla(e$uniones, c("original", "final")); e })
  if (length(x$edad) == 0) x["edad"] <- list(NULL)
  x$version <- NULL
  x
}
