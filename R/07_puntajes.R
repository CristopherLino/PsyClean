# ============================================================================
# PsyClean 3.0 - PUNTAJES
# ============================================================================
# Cada puntaje es una lista:
#   nombre "Vigor", items c("UWES2", "UWES4"), metodo "suma" / "promedio",
#   max_vacios 0  -> cuántos ítems vacíos se toleran; con más, el puntaje es NA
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
