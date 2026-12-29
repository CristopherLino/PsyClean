base_vac <- function() { d <- as.data.frame(matrix(rep(c(1, 2, 3, 4, 5, 5), 5), 6)); names(d) <- paste("Pregunta", 1:5); d[2, 3] <- NA; d[4, c(2, 5)] <- NA; d }
receta_vac <- function(d, m = 0, falta = NULL) { cf <- config_vacia(d); cf$columnas$tipo <- "item"; cf$edad <- NULL
  cf$escalas <- list(list(nombre = "BP", prefijo = "BP", items = names(d), alternativas = as.character(1:5), codigos = 1:5, inversos = integer()))
  cf$puntajes <- list(c(list(nombre = "Total", items = paste0("BP", 1:5), metodo = "suma", max_vacios = m), if (!is.null(falta)) list(si_falta = falta)),
                      list(nombre = "Dos", items = c("BP1", "BP3"), metodo = "promedio", max_vacios = 0)); cf }

test_that("dice quién dejó ítems vacíos y cuáles", {
  d <- base_vac(); r <- ejecutar_limpieza(d, receta_vac(d)); v <- r$vacios[r$vacios$Puntaje == "Total", ]
  expect_equal(v$ID, c(3, 5)); expect_equal(v$Faltan, c("BP3", "BP2, BP5")); expect_equal(unique(v$Decision), "Sin puntaje")
  expect_equal(nrow(r$datos), 6); expect_equal(sum(is.na(r$datos$Total)), 2); expect_match(redactar_vacios(r)[1], "4 de 6 participantes")
  expect_true("Ítems vacíos" %in% names(libro_codigos(r)))
  expect_null(ejecutar_limpieza(d[-c(2, 4), ], receta_vac(d))$vacios)
})

test_that("calcular y excluir hacen lo que dicen", {
  d <- base_vac(); r <- ejecutar_limpieza(d, receta_vac(d, 1)); expect_equal(r$datos$Total, c(5, 10, 15, NA, 25, 25))
  expect_equal(r$vacios$Decision[1:2], c("Calculado con lo respondido", "Sin puntaje")); expect_match(redactar_vacios(r)[1], "se calculó el puntaje de 1 participante con hasta 1 ítem vacío")
  r <- ejecutar_limpieza(d, receta_vac(d, 0, "excluir")); expect_equal(r$datos$ID, c(2, 4, 6, 7)); expect_equal(r$excluidos$ID, c(3, 5)); expect_equal(utils::tail(r$resumen$Quedan, 1), 4)
  expect_match(r$excluidos$Motivo[2], "BP2, BP5"); expect_match(redactar_vacios(r), "se excluyó a 2 participantes"); expect_equal(nrow(r$vacios), 2); expect_false(anyNA(r$datos$Dos))
  r <- ejecutar_limpieza(d, receta_vac(d, 1, "excluir")); expect_equal(r$excluidos$ID, 5); expect_equal(r$datos$Total[2], 10)
})

test_that("los botones cambian la regla y el tope es razonable", {
  s <- receta_vac(base_vac())$puntajes[[1]]; expect_equal(decidir_vacios(s, "calcular")$max_vacios, 1)
  x <- decidir_vacios(s, "excluir"); expect_equal(x$si_falta, "excluir"); expect_equal(decidir_vacios(x, "dejar"), s)
  expect_equal(vapply(c(1, 2, 3, 6, 10, 20), tope_vacios, 1), c(0, 0, 1, 1, 2, 4))
})

test_that("la decisión pasa al avance y al script, que funciona con puntajes vacíos", {
  d <- base_vac(); s <- sugerir_clasificacion(d); s$tipo <- "item"; f <- tempfile(fileext = ".json"); p <- list(nombre = "T", items = names(d), metodo = "suma", max_vacios = 0, si_falta = "excluir")
  avance_a_json(list(cols = s, corr = data.frame(col = character(), original = character(), final = character()), excl = list(), escalas = list(), puntajes = list(p), orden = list(), calidad = list(invariables = FALSE, mahalanobis = FALSE, p = .001), visitados = 1L), f)
  expect_equal(avance_desde_json(f, d)$puntajes[[1]], p)
  old <- getwd(); on.exit(setwd(old))
  for (falta in list(NULL, "excluir")) {
    setwd(old); dir <- tempfile(); dir.create(dir); openxlsx::write.xlsx(d, file.path(dir, "d.xlsx")); cf <- receta_vac(d, 0, falta); generar_script(cf, "d.xlsx", file.path(dir, "s.R"), carpeta_motor); setwd(dir)
    # Solo con lo que trae el script: sin las funciones de la app
    writeLines(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "--encoding=UTF-8", "s.R"), stdout = TRUE, stderr = TRUE), "salida.txt")
    expect_true(file.exists("libro_de_codigos.xlsx"), info = paste(readLines("salida.txt"), collapse = "\n"))
    expect_equal(nrow(readxl::read_excel("df_final.xlsx")), if (is.null(falta)) 6 else 4)
  }
})
