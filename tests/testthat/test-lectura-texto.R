test_that("lee xlsx y csv, con preguntas repetidas y filas vacías", {
  f <- tempfile(fileext = ".xlsx"); d <- data.frame(a = c("x", NA, "y"), b = c(1, NA, 3), c = c("Sí", NA, "No"))
  names(d) <- c("Pregunta", "Edad", "Pregunta"); openxlsx::write.xlsx(d, f)
  r <- leer_formulario(f)
  expect_equal(names(r), c("Pregunta", "Edad", "Pregunta (2)"))
  expect_equal(nrow(r), 2); expect_equal(attr(r, "fila_original"), c(2L, 4L))
  for (enc in c("UTF-8", "windows-1252")) {
    g <- tempfile(fileext = ".csv")
    writeBin(charToRaw(iconv("Edad;¿Tiene niños?\n18;Sí\n20;No\n", "UTF-8", enc)), g)
    r <- leer_formulario(g); expect_equal(names(r)[2], "¿Tiene niños?"); expect_equal(r[[2]], c("Sí", "No")); expect_type(r$Edad, "integer")
  }
  expect_error(leer_formulario("x.docx"), "Formato no admitido")
})


test_that("clasifica columnas y separa escalas", {
  s <- sugerir_clasificacion(form_simple())
  expect_equal(s$tipo, c("eliminar", "consentimiento", "sociodemografica", "sociodemografica", "item", "item", "item"))
  expect_equal(s$nuevo[3:4], c("Edad", "Departamento"))
  g <- sugerir_clasificacion(form_guia())
  expect_equal(as.integer(table(g$bloque)), c(17L, 10L, 9L))
  # Cuadrículas con la misma escala de respuesta, sin numeración
  m <- as.data.frame(matrix(rep(c("Sí", "No"), 40), 10)); names(m) <- c(paste0("Estrés [ítem ", letters[1:4], "]"), paste0("Apoyo [ítem ", letters[1:4], "]"))
  expect_equal(sugerir_clasificacion(m)$bloque, rep(1:2, each = 4))
})


test_that("limpia la edad escrita de distintas formas, sin eliminar casos", {
  r <- limpiar_edad(c("18 años", "18 AÑOS", "20", "18 años y 6 meses", "veinte", NA, "2003", "18 o 19", " 21 ", "19.0", "tengo 24 anos"))
  expect_equal(r$edad, c(18, 18, 20, 18, NA, NA, NA, NA, 21, 19, 24))
  expect_equal(r$estado[5:8], c("sin número", "vacía", "no plausible", "ambigua"))
  expect_equal(limpiar_edad(c(18, 25, NA))$edad, c(18, 25, NA))
})


test_that("agrupa respuestas abiertas y marca las dudosas", {
  a <- sugerir_agrupaciones(c("Apurímac", "Apurimac", "Apurimac", "Apurimac - Grau", "Lima", "Lima", "lima ", "Ica", "Limma"))
  f <- setNames(a$final, a$original)
  expect_equal(unname(f[c("Apurimac", "Apurimac - Grau", "lima ", "Ica")]), c("Apurímac", "Apurímac", "Lima", "Ica"))
  expect_equal(a$confianza[a$original == "Apurimac - Grau"], "revisar")
  expect_equal(a$confianza[a$original == "Apurimac"], "alta")
  expect_equal(aplicar_correcciones(c("Apurimac", NA, "Ica"), a), c("Apurímac", NA, "Ica"))
  expect_equal(nrow(sugerir_agrupaciones(c(NA, ""))), 0)
})


test_that("los catálogos nunca eliminan casos ni inventan ceros", {
  skip_if_not_installed("ThesiStats")
  r <- sugerir_normalizacion(c("Pscologia", "asdf", NA), "carrera")
  expect_equal(r$final[match(c("Pscologia", "asdf"), r$original)], c("Psicología", "asdf"))
  expect_equal(r$confianza[r$original == "Pscologia"], "revisar")
  expect_equal(sugerir_normalizacion("egresado", "ciclo")$final, "egresado")
  t <- sugerir_normalizacion(c("nada", "2 años"), "tiempo_relacion")
  expect_equal(t$final[match(c("nada", "2 años"), t$original)], c("nada", "24"))
})


test_that("aplica criterios en orden y cuenta cada caso una vez", {
  d <- data.frame(ID = 1:7, Acepto = c("Sí", "No", "Sí", "Sí", NA, "Sí", "Sí"), Edad = c(20, 15, 15, NA, 30, 40, 20),
                  Correo = c("a@x", "b@x", "c@x", "d@x", "e@x", "f@x", "A@x "))
  r <- aplicar_exclusiones(d, list(list(tipo = "categoria", variable = "Acepto", valores = "Sí"),
    list(tipo = "rango", variable = "Edad", min = 18, max = 30), list(tipo = "duplicado", variable = "Correo")))
  expect_equal(r$datos$ID, 1L)
  expect_equal(sort(r$excluidos$ID), 2:7); expect_false(anyDuplicated(r$excluidos$ID) > 0)
  expect_equal(sum(r$resumen$Excluidos), 6)
  expect_true("Edad sin dato válido" %in% r$excluidos$Motivo)
  ult <- aplicar_exclusiones(d, list(list(tipo = "duplicado", variable = "Correo", conservar = "ultimo")))
  expect_false(1 %in% ult$datos$ID)
  exc <- aplicar_exclusiones(d, list(list(tipo = "categoria", variable = "Acepto", valores = "No", accion = "excluir")))
  expect_equal(exc$datos$ID, c(1L, 3:7))
  expect_error(aplicar_exclusiones(data.frame(ID = 1, E = "9 años"), list(list(tipo = "rango", variable = "E", min = 18))), "no es un número")
})


test_that("casos difíciles de lectura y texto", {
  uno <- tempfile(fileext = ".xlsx"); openxlsx::write.xlsx(data.frame(Edad = "20 años", b = "x"), uno)
  expect_equal(nrow(leer_formulario(uno)), 1)
  vacio <- tempfile(fileext = ".xlsx"); openxlsx::write.xlsx(data.frame(a = 1)[0, , drop = FALSE], vacio)
  expect_error(leer_formulario(vacio), "no tiene respuestas")
  expect_equal(nrow(sugerir_agrupaciones(c("Hombre", "Mujer", "Mujer", "5", "6"))), 4)
  a <- sugerir_agrupaciones(c("Hombre", "Mujer", "Mujer", "5", "6")); expect_equal(a$final, a$original)
  b <- sugerir_agrupaciones(c("Soltero", "Soltera", "Soltera")); expect_true(all(b$confianza[b$original != b$final] == "revisar"))
  n <- sugerir_nombres(c("¿Cuál es su edad?", "Edad de su hijo", "¿Con quién vive actualmente?", "???"))
  expect_false(anyDuplicated(n) > 0); expect_true(all(grepl("^[[:alpha:]][[:alnum:]_]*$", n)))
})

test_that("departamentos, mayúsculas y nombres de preguntas numeradas", {
  x <- c("cajamarca", "Ayacucho- huanta", "Puerto Maldonado - Madre de Dios", "Cuzco", "Lima y Callao", "Bogotá", "Ica")
  r <- sugerir_normalizacion(x, "departamento")
  expect_equal(r$final[match(x, r$original)], c("Cajamarca", "Ayacucho", "Madre de Dios", "Cusco", "Lima y Callao", "Bogotá", "Ica"))
  a <- sugerir_agrupaciones(c("Lima", "Cusco", "cajamarca")); expect_true("Cajamarca" %in% a$final)
  expect_equal(sugerir_nombres(c("4. ¿Cómo te sientes hoy?", "11. ¿En qué tipo de colegio estudiaste antes de la universidad?")), c("Sientes_hoy", "Tipo_colegio"))
})

test_that("una edad escrita en letras se puede corregir a mano", {
  d <- form_simple(); cf <- config_simple(d)
  cf$correcciones <- data.frame(variable = "Edad", original = "veinte", final = "20")
  r <- ejecutar_limpieza(d, cf)
  expect_equal(r$datos$Edad, c(18, 9, 25, 20, 30, 22))
  a <- libro_codigos(r)$`Respuestas abiertas`; expect_equal(a$`Respuesta final`[a$`Respuesta original` == "veinte"], "20")
})

test_that("propone como aceptación distintas redacciones y nunca una negativa", {
  si <- c("Sí", "SI", "Sí.", "Sí acepto participar", "Acepto", "De acuerdo", "Autorizo", "Estoy de acuerdo", "He leído y acepto participar", "Doy mi consentimiento",
          "Deseo participar", "Consiento", "Yo acepto", "1. Sí", "a) Acepto", "Yes, I agree")
  no <- c("No", "No acepto", "No, gracias", "No estoy de acuerdo", "No deseo participar", "En desacuerdo", "He leído, pero no acepto", "2. No", "b) No acepto",
          "Rechazo participar", "No doy mi consentimiento", "Tal vez", "Sin respuesta", NA)
  expect_equal(si[!parece_aceptacion(si)], character()); expect_equal(no[parece_aceptacion(no)], character())
})
