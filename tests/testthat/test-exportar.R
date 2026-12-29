test_that("el libro de códigos registra nombres, alternativas y correcciones", {
  d <- form_simple(); cf <- config_simple(d)
  a <- sugerir_agrupaciones(d[[4]]); cf$correcciones <- data.frame(variable = "Departamento", a[c("original", "final")])
  cf$exclusiones <- list(list(tipo = "categoria", variable = "Consentimiento", valores = "Sí, acepto."))
  cf$puntajes <- list(list(nombre = "Bienestar_total", items = paste0("BI", 1:3)))
  r <- ejecutar_limpieza(d, cf); f <- tempfile(fileext = ".xlsx"); guardar_excel(libro_codigos(r), f)
  expect_equal(openxlsx::getSheetNames(f), c("Variables", "Alternativas", "Respuestas abiertas", "Puntajes", "Exclusiones", "Ítems vacíos", "No reconocidas"))
  v <- readxl::read_excel(f, "Variables")
  expect_true(all(names(d) %in% v$`Nombre original`))
  expect_equal(v$`Nombre nuevo`[match("2. Me siento mal", v$`Nombre original`)], "BI2")
  expect_equal(v$Inverso[match("2. Me siento mal", v$`Nombre original`)], "Sí")
  expect_equal(v$`En la base final`[2], "No (eliminada)")
  al <- readxl::read_excel(f, "Alternativas"); expect_equal(al$`Código`, 1:5); expect_equal(al$`Código si es inverso`, as.character(5:1))
  ab <- readxl::read_excel(f, "Respuestas abiertas")
  expect_equal(ab$`Respuesta final`[match(c("18 años", "veinte", "Apurimac - Grau"), ab$`Respuesta original`)], c("18", "(vacío)", "Apurímac"))
  expect_false("Consentimiento" %in% names(r$datos)); expect_match(redactar_participantes(r), "De 6 casos iniciales, se excluyeron 2")
})


test_that("la tabla de participantes funciona sin Sexo ni Edad", {
  t <- tabla_participantes(data.frame(Ciclo = c("I", "II", NA)), "Ciclo")
  expect_equal(t$Caracteristica, c("Ciclo", "I", "II", "No responde")); expect_equal(t$pct[2], "33.3")
  f <- tempfile(fileext = ".docx"); guardar_tabla_participantes(form_guia(), "Sexo", f); expect_gt(file.size(f), 5000)
})


test_that("un número puede mostrarse como categorías en la tabla, en orden numérico", {
  d <- data.frame(Ciclo = c(2, 10, 3, 2, NA)); t <- tabla_participantes(d, "Ciclo"); expect_true("M (DE)" %in% t$Caracteristica)
  d$Ciclo <- como_categoria(d$Ciclo); t <- tabla_participantes(d, "Ciclo")
  expect_equal(t$Caracteristica, c("Ciclo", "2", "3", "10", "No responde")); expect_equal(t$n[-1], c("2", "1", "1", "1")); expect_equal(t$pct[-1], c("40.0", "20.0", "20.0", "20.0"))
  f <- tempfile(fileext = ".docx"); guardar_tabla_participantes(d, "Ciclo", f); x <- officer::docx_summary(officer::read_docx(f))$text
  expect_false(any(grepl("desviación", x))); expect_true(any(grepl("N = 5.", x, fixed = TRUE)))
})
