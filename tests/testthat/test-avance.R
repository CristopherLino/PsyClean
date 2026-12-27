test_that("el avance se guarda y se recupera igual", {
  d <- leer_formulario(file.path(dirname(carpeta_motor), "ejemplo/formulario_ejemplo.xlsx")); s <- sugerir_clasificacion(d)
  it <- s$original[which(s$bloque == 1)]
  e <- completar_escala(d, list(id = "e1", nombre = "Estrés", prefijo = "EST", items = it, inversos = it[c(3, 6)]))
  x <- list(cols = s, edad = names(d)[4], corr = data.frame(col = names(d)[7], original = "lima", final = "Lima"),
    excl = list(list(tipo = "categoria", variable = names(d)[3], valores = "Sí, acepto participar", accion = "conservar"), list(tipo = "rango", variable = names(d)[4], min = 18)),
    escalas = list(e), puntajes = list(list(nombre = "Total", items = it, metodo = "suma", max_vacios = 1)), orden = list(Sexo = c("Mujer", "Hombre")), como_cat = names(d)[4],
    calidad = list(invariables = TRUE, n = NULL, mahalanobis = FALSE, p = .001, cons_inv = "11", cons_ati = NULL), visitados = 1:4)
  f <- tempfile(fileext = ".json"); avance_a_json(x, f); y <- avance_desde_json(f, d)
  expect_equal(y$cols[c("original", "nuevo", "tipo")], x$cols[c("original", "nuevo", "tipo")]); expect_equal(y$excl, x$excl); expect_equal(y$corr, x$corr)
  campos <- c("nombre", "prefijo", "items", "inversos", "alternativas", "inicio", "confirmado"); expect_equal(y$escalas[[1]][campos], e[campos])
  expect_equal(y$puntajes, x$puntajes); expect_equal(y$orden, x$orden); expect_equal(y$como_cat, x$como_cat); expect_equal(y$calidad$cons_inv, "11"); expect_length(y$calidad$cons_ati, 0)
  # Un avance casi vacío también se recupera
  v <- list(cols = s, edad = NULL, corr = x$corr[0, ], excl = list(), escalas = list(), puntajes = list(), orden = list(), calidad = list(invariables = FALSE, mahalanobis = FALSE, p = .001), visitados = 1L)
  avance_a_json(v, f); z <- avance_desde_json(f, d); expect_length(z$escalas, 0); expect_equal(nrow(z$corr), 0); expect_null(z$edad); expect_length(z$como_cat, 0)
  expect_error(avance_desde_json(f, d[-1]), "otro formulario")
  writeLines('{"a":1}', f); expect_error(avance_desde_json(f, d), "no es un avance")
  writeLines("hola", f); expect_error(avance_desde_json(f, d), "no es un avance")
})

test_that("una escala de acuerdo de 4 opciones no pide un punto medio", {
  r <- detectar_alternativas(data.frame(a = c("Totalmente en desacuerdo", "En desacuerdo", "De acuerdo", "Totalmente de acuerdo")), "a")
  expect_true(r$reconocido); expect_length(r$faltantes, 0)
})

test_that("los avances guardados con el nombre anterior de la app siguen abriendo", {
  d <- leer_formulario(file.path(dirname(carpeta_motor), "ejemplo/formulario_ejemplo.xlsx")); f <- tempfile(fileext = ".json")
  jsonlite::write_json(list(formato = "psiclean", version = 1, cols = as.list(sugerir_clasificacion(d)[c("original", "nuevo", "tipo")])), f)
  expect_equal(avance_desde_json(f, d)$cols$original, names(d))
})
