# ============================================================================
# PsyClean 3.0 - CALIDAD DE LAS RESPUESTAS
# ============================================================================
# Se evalúa ANTES de invertir ítems: así se detecta a quien marcó siempre la
# misma opción. Solo señala casos; excluirlos es decisión del usuario.

# instrumentos: lista con nombre; cada elemento, un vector de ítems codificados
detectar_invariables <- function(df, instrumentos, n_invariables = length(instrumentos), id = "ID") {
  inv <- vapply(instrumentos, function(it) {
    m <- as.matrix(df[it])
    apply(m, 1, function(x) { x <- x[!is.na(x)]; length(x) > 1 && length(unique(x)) == 1 })
  }, logical(nrow(df)))
  n <- rowSums(matrix(inv, nrow = nrow(df)))
  sel <- length(instrumentos) > 0 & n >= max(1, n_invariables)
  data.frame(ID = df[[id]][sel],
             Motivo = rep(paste0("Respuestas invariables (", n[sel], " de ", length(instrumentos), " escalas)"), length.out = sum(sel)),
             stringsAsFactors = FALSE)
}

# Distancia de Mahalanobis con todos los ítems. Si no se puede calcular,
# explica por qué en "aviso" en lugar de detener la app.
detectar_atipicos <- function(df, items, p_corte = .001, id = "ID") {
  nada <- data.frame(ID = df[[id]][0], D2 = numeric(), p = numeric())
  salida <- function(casos = nada, aviso = NULL, sin_evaluar = 0L) list(casos = casos, aviso = aviso, sin_evaluar = sin_evaluar)
  m <- as.matrix(df[items]); ok <- stats::complete.cases(m)
  sin <- sum(!ok); m <- m[ok, , drop = FALSE]
  if (ncol(m) < 2) return(salida(aviso = "Se necesitan al menos dos ítems.", sin_evaluar = sin))
  if (nrow(m) <= ncol(m) + 1) return(salida(aviso = paste0("No se puede calcular: hay ", nrow(m), " casos completos y ", ncol(m), " ítems. Se necesitan más casos que ítems."), sin_evaluar = sin))
  S <- stats::cov(m)
  if (qr(S)$rank < ncol(S)) return(salida(aviso = "No se puede calcular: hay ítems sin variación o que repiten la misma información.", sin_evaluar = sin))
  d2 <- tryCatch(stats::mahalanobis(m, colMeans(m), S), error = function(e) NULL)
  if (is.null(d2)) return(salida(aviso = "No se puede calcular: los ítems están demasiado relacionados entre sí.", sin_evaluar = sin))
  p <- stats::pchisq(d2, ncol(m), lower.tail = FALSE)
  sel <- which(p < p_corte); sel <- sel[order(-d2[sel])]
  salida(data.frame(ID = df[[id]][ok][sel], D2 = round(d2[sel], 2), p = p[sel], row.names = NULL), sin_evaluar = sin)
}
