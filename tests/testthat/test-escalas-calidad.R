test_that("detecta alternativas, su orden y las que nadie marcó", {
  d <- data.frame(a = c("Siempre", "a veces", "Casi nunca"), b = c("A veces", "Casi siempre", NA))
  r <- detectar_alternativas(d, c("a", "b"))
  expect_true(r$reconocido); expect_equal(normalizar_texto(r$tabla$respuesta), c("casi nunca", "a veces", "casi siempre", "siempre"))
  expect_equal(r$faltantes, "Nunca"); expect_equal(normalizar_texto(r$completas), c("nunca", "casi nunca", "a veces", "casi siempre", "siempre"))
  expect_false(detectar_alternativas(data.frame(a = c("Azul", "Rojo")), "a")$reconocido)
  n <- detectar_alternativas(data.frame(a = c(10, 1, 2)), "a"); expect_equal(n$tabla$respuesta, c("1", "2", "10"))
  expect_equal(numero_alternativa(c("1 = nunca", "a veces (3)", "4", "nunca")), c(1, 3, 4, NA))
})


test_that("codifica, invierte y avisa lo no reconocido", {
  r <- ejecutar_limpieza(form_simple(), config_simple())
  expect_equal(r$datos$BI1, c(1, 5, 3, 5, 3, 1))
  expect_equal(r$datos$BI2, c(1, 5, 3, 5, NA, 5))
  expect_equal(r$no_reconocidas$Respuesta, "Tal vez")
  expect_true(any(grepl("no coincide con ninguna", r$avisos)))
})


test_that("codifica respuestas que ya son números y códigos desde 0", {
  d <- data.frame(p1 = c(1, 5, 3), p2 = c(2, 4, 5), p3 = c(1, 1, 2))
  cf <- config_vacia(d); cf$columnas$tipo <- "item"
  cf$escalas <- list(list(prefijo = "X", items = names(d), alternativas = as.character(1:5), codigos = 0:4, inversos = 3))
  r <- ejecutar_limpieza(d, cf)$datos
  expect_equal(r$X1, c(0, 4, 2)); expect_equal(r$X3, c(4, 4, 3))
})


test_that("admite más de tres escalas y prefijos que se contienen", {
  op <- c("No", "Sí"); set.seed(2)
  d <- as.data.frame(matrix(sample(op, 200, TRUE), 10)); names(d) <- paste("Pregunta", 1:20)
  cf <- config_vacia(d); cf$columnas$tipo <- "item"
  cf$escalas <- lapply(1:5, function(i) list(prefijo = c("A", "AB", "ABC", "D", "E_")[i], items = names(d)[(i - 1) * 4 + 1:4], alternativas = op, codigos = 0:1))
  r <- ejecutar_limpieza(d, cf)
  expect_equal(ncol(r$datos), 21); expect_equal(r$datos$AB1, as.numeric(d[["Pregunta 5"]] == "Sí"))
  cf$escalas[[2]]$prefijo <- "A"; expect_error(ejecutar_limpieza(d, cf), "mismo prefijo")
})


test_that("los puntajes no cuentan los vacíos como cero", {
  d <- data.frame(a = c(1, 2), b = c(3, NA), c = c(5, 4))
  p <- function(...) calcular_puntaje(d, list(nombre = "T", items = c("a", "b", "c"), ...))
  expect_equal(p(metodo = "suma"), c(9, NA)); expect_equal(p(metodo = "suma", max_vacios = 1), c(9, 9))
  expect_equal(p(metodo = "promedio", max_vacios = 1), c(3, 3))
})


test_that("Mahalanobis explica cuando no se puede calcular", {
  d <- data.frame(ID = 1:3, a = 1:3, b = c(2, 1, 3), c = c(1, 1, 2))
  expect_match(detectar_atipicos(d, c("a", "b", "c"))$aviso, "más casos que ítems")
  e <- data.frame(ID = 1:50, a = rnorm(50), b = 1); expect_match(detectar_atipicos(e, c("a", "b"))$aviso, "sin variación")
})


test_that("se puede conservar un caso señalado y quedarse sin casos no falla", {
  d <- form_guia(); cf <- config_guia(d)
  ex <- ejecutar_limpieza(d, cf)$excluidos; inv <- ex$ID[grepl("invariables", ex$Motivo)]
  expect_true(all(2:4 %in% inv))
  cf$calidad$conservar_ids <- 2; expect_true(2 %in% ejecutar_limpieza(d, cf)$datos$ID)
  cf$exclusiones[[2]]$min <- 90; cf$exclusiones[[2]]$max <- 99
  r <- ejecutar_limpieza(d, cf); expect_equal(nrow(r$datos), 0); expect_true(any(grepl("Ningún caso", r$avisos)))
  guardar_excel(libro_codigos(r), tempfile(fileext = ".xlsx"))
})


test_that("los errores de configuración se explican", {
  d <- form_simple(); cf <- config_simple(d)
  p <- function(f) validar_config(d, f(cf))
  expect_length(p(identity), 0)
  expect_match(p(function(z) { z$escalas[[1]]$codigos <- 1:3; z }), "código numérico")
  expect_match(p(function(z) { z$escalas[[1]]$prefijo <- "1 x"; z }), "prefijo")
  expect_match(p(function(z) { z$columnas$nuevo[4] <- "BI1"; z }), "Nombres repetidos")
  expect_match(p(function(z) { z$columnas$nuevo[4] <- "Edad"; z }), "Nombres repetidos")
  expect_match(p(function(z) { z$puntajes <- list(list(nombre = "T", items = "BI9")); z }), "no existen")
  expect_match(validar_config(d[-1], cf), "mismo formulario")
})

test_that("una respuesta suelta no impide reconocer la escala", {
  d <- data.frame(a = c(rep(c("Casi nunca", "A veces", "Casi siempre", "Siempre"), 10), "tal vez"))
  r <- detectar_alternativas(d, "a")
  expect_false(r$reconocido); expect_equal(r$sueltas, "tal vez"); expect_equal(r$faltantes, "Nunca")
  expect_equal(r$completas, c("Nunca", "Casi nunca", "A veces", "Casi siempre", "Siempre", "tal vez"))
})
