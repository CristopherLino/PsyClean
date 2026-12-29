# ============================================================================
# PsyClean 3.0 - PUNTAJES
# ============================================================================
# Cada puntaje es una lista:
#   nombre "Vigor", items c("UWES2", "UWES4"), metodo "suma" / "promedio",
#   max_vacios 0  -> cuántos ítems vacíos se toleran; con más, el puntaje es NA
#   si_falta   "dejar" (se omite): el caso sigue en la base, sin ese puntaje
#              "excluir": quien quede sin este puntaje sale de la base
# Con vacíos tolerados, la suma se prorratea (promedio de lo respondido por el
# número de ítems). Un vacío nunca se cuenta como 0.

validar_puntajes <- function(puntajes, columnas) {
  p <- character(); add <- function(...) p <<- c(p, paste0(...))
  nom <- unlist(lapply(puntajes, `[[`, "nombre"))
  for (s in puntajes) {
    if (is.null(s$nombre) || !grepl("^[[:alpha:]][[:alnum:]_.]*$", s$nombre))
      add("El nombre del puntaje '", s$nombre, "' debe empezar con una letra y no tener espacios.")
    if (length(s$items) == 0) add("El puntaje ", s$nombre, " no tiene ítems.")
    if (anyDuplicated(s$items)) add("El puntaje ", s$nombre, " tiene ítems repetidos.")
    f <- setdiff(s$items, columnas)
    if (length(f)) add("El puntaje ", s$nombre, " usa ítems que no existen: ", paste(f, collapse = ", "), ".")
    if (!(s$metodo %||% "suma") %in% c("suma", "promedio")) add("El puntaje ", s$nombre, " debe ser suma o promedio.")
    if ((s$max_vacios %||% 0) >= max(1, length(s$items))) add("El puntaje ", s$nombre, " no puede tolerar todos sus ítems vacíos.")
  }
  if (anyDuplicated(nom)) add("Hay puntajes con el mismo nombre: ", paste(unique(nom[duplicated(nom)]), collapse = ", "), ".")
  return(p)
}

calcular_puntaje <- function(df, s) {
  m <- as.matrix(df[s$items])
  vac <- rowSums(is.na(m))
  r <- rowMeans(m, na.rm = TRUE)
  if ((s$metodo %||% "suma") == "suma") r <- r * ncol(m)
  r[vac > (s$max_vacios %||% 0)] <- NA
  # Evita residuos como 11.999999999999998
  unname(round(r, 10))
}

# Quién dejó ítems vacíos y cuáles: una fila por persona
items_vacios <- function(df, items) {
  m <- is.na(as.matrix(df[items])); q <- which(rowSums(m) > 0)
  data.frame(ID = df$ID[q], Faltan = vapply(q, function(i) paste(items[m[i, ]], collapse = ", "), ""), Vacios = as.integer(rowSums(m)[q]),
             stringsAsFactors = FALSE, row.names = NULL)
}

DECISIONES_VACIOS <- c(sin = "Sin puntaje", calculado = "Calculado con lo respondido", excluido = "Caso excluido")

detalle_vacios <- function(df, s) {
  v <- items_vacios(df, s$items); if (!nrow(v)) return(NULL)
  cbind(Puntaje = s$nombre, v, Items = length(s$items),
        Decision = unname(DECISIONES_VACIOS[ifelse(is.na(df[[s$nombre]][match(v$ID, df$ID)]), if (identical(s$si_falta, "excluir")) "excluido" else "sin", "calculado")]))
}

# Frases para el método, una por puntaje con ítems vacíos
redactar_vacios <- function(resultado) {
  v <- resultado$vacios; if (!NROW(v)) return(character())
  per <- function(n) cuantos(n, "participante", "participantes")
  vapply(unique(v$Puntaje), function(p) {
    s <- Find(function(z) z$nombre == p, resultado$config$puntajes); n <- table(factor(v$Decision[v$Puntaje == p], DECISIONES_VACIOS)); f <- character()
    if (n[2]) f <- c(f, paste0("se calculó el puntaje de ", per(n[2]), " con hasta ", cuantos(s$max_vacios, "ítem vacío", "ítems vacíos"),
                               if ((s$metodo %||% "suma") == "suma") ", ajustando la suma en proporción a los ítems respondidos" else ", con el promedio de los ítems respondidos"))
    if (n[1]) f <- c(f, paste0("no se calculó el puntaje de ", per(n[1]), " por tener ítems vacíos, por lo que esta variable se analiza con ", sum(!is.na(resultado$datos[[p]])), " de ", per(nrow(resultado$datos))))
    if (n[3]) f <- c(f, paste0("se excluyó a ", per(n[3]), " por tener ítems vacíos"))
    paste0("En ", gsub("_", " ", p), ", ", paste(f, collapse = "; además, "), ".")
  }, "", USE.NAMES = FALSE)
}

