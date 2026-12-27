# ============================================================================
# PsyClean 3.0 - CRITERIOS DE EXCLUSIÓN
# ============================================================================
# Cada criterio es una lista:
#   list(tipo = "categoria", variable, valores, accion = "conservar" / "excluir")
#   list(tipo = "rango", variable, min, max)            (min o max pueden faltar)
#   list(tipo = "vacio", variable)
#   list(tipo = "duplicado", variable, conservar = "primero" / "ultimo")
# Opcional en todos: etiqueta (texto del motivo).
# En "conservar" y "rango", quien no respondió se excluye y se informa aparte;
# con vacios = "conservar" se queda en la base.

evaluar_criterio <- function(df, cr) {
  faltan <- setdiff(cr$variable, names(df))
  if (length(faltan)) stop("El criterio usa una variable que no existe: ", paste(faltan, collapse = ", "), call. = FALSE)
  if (length(cr$variable) == 0) stop("Falta elegir la variable del criterio.", call. = FALSE)
  if (cr$tipo != "duplicado" && length(cr$variable) != 1) stop("Este criterio admite una sola variable.", call. = FALSE)
  x <- df[[cr$variable[1]]]
  vac <- es_vacio(x)
  conserva_vacios <- identical(cr$vacios, "conservar")
  fuera <- rep(FALSE, nrow(df)); sin_dato <- fuera

  if (cr$tipo == "categoria") {
    if (length(cr$valores) == 0) stop("Elige al menos una respuesta para el criterio de ", cr$variable, ".", call. = FALSE)
    esta <- !vac & as.character(x) %in% as.character(cr$valores)
    if (identical(cr$accion %||% "conservar", "conservar")) {
      fuera <- !vac & !esta
      sin_dato <- vac & !conserva_vacios
    } else fuera <- esta
  } else if (cr$tipo == "rango") {
    num <- if (is.numeric(x)) x else suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
    raro <- !vac & is.na(num)
    if (any(raro)) stop("'", cr$variable, "' tiene ", cuantos(sum(raro), "respuesta que no es un número", "respuestas que no son números"), " (p. ej. \"",
                        x[raro][1], "\"). Limpia esa variable antes de aplicar el rango.", call. = FALSE)
    mn <- cr$min %||% -Inf; mx <- cr$max %||% Inf
    if (mn > mx) stop("El mínimo no puede ser mayor que el máximo.", call. = FALSE)
    fuera <- !vac & (num < mn | num > mx)
    sin_dato <- vac & !conserva_vacios
  } else if (cr$tipo == "vacio") {
    sin_dato <- vac
  } else if (cr$tipo == "duplicado") {
    partes <- lapply(cr$variable, function(v) normalizar_texto(df[[v]]))
    completo <- Reduce(`&`, lapply(partes, function(p) !is.na(p)))
    clave <- do.call(paste, c(partes, sep = "\r"))
    fuera <- completo
    fuera[completo] <- duplicated(clave[completo], fromLast = identical(cr$conservar, "ultimo"))
  } else stop("Tipo de criterio desconocido: ", cr$tipo, call. = FALSE)

  list(fuera = fuera, sin_dato = sin_dato)
}

etiqueta_criterio <- function(cr) {
  if (!is.null(cr$etiqueta) && nzchar(cr$etiqueta)) return(cr$etiqueta)
  v <- paste(cr$variable, collapse = " + "); val <- paste(cr$valores, collapse = ", ")
  switch(cr$tipo,
    categoria = if (identical(cr$accion %||% "conservar", "conservar")) paste0(v, ": respuesta distinta de ", val)
                else paste0(v, ": ", val),
    rango = if (is.null(cr$max)) paste0(v, " menor de ", cr$min)
            else if (is.null(cr$min)) paste0(v, " mayor de ", cr$max)
            else paste0(v, " fuera de ", cr$min, " a ", cr$max),
    vacio = paste0(v, " sin responder"),
    duplicado = paste0("Respuesta duplicada (", v, ")"))
}

# Aplica los criterios en orden. Cada caso se cuenta solo en el primero que incumple.
aplicar_exclusiones <- function(df, criterios, id = "ID") {
  excluidos <- data.frame(ID = df[[id]][0], Motivo = character(), stringsAsFactors = FALSE)
  resumen <- data.frame(Paso = "Muestra inicial", Excluidos = 0L, Quedan = nrow(df), stringsAsFactors = FALSE)
  for (cr in criterios) {
    e <- evaluar_criterio(df, cr)
    et <- etiqueta_criterio(cr)
    motivo <- rep(NA_character_, nrow(df))
    motivo[e$fuera] <- et
    motivo[e$sin_dato] <- if (cr$tipo == "vacio") et else paste0(cr$variable[1], " sin dato válido")
    for (m in unique(c(et, stats::na.omit(motivo)))) {
      sel <- !is.na(motivo) & motivo == m
      excluidos <- rbind(excluidos, data.frame(ID = df[[id]][sel], Motivo = motivo[sel], stringsAsFactors = FALSE))
      df <- df[!sel, , drop = FALSE]; motivo <- motivo[!sel]
      resumen <- rbind(resumen, data.frame(Paso = m, Excluidos = sum(sel), Quedan = nrow(df), stringsAsFactors = FALSE))
    }
  }
  rownames(df) <- NULL
  list(datos = df, excluidos = excluidos, resumen = resumen)
}
