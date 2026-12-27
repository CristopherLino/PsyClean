base_union <- function(k = 5, mal = 2, op = c("Nunca", "Raras veces", "Algunas veces", "Muchas veces", "Siempre")) {
  set.seed(1); d <- as.data.frame(lapply(1:k, function(i) sample(op, 80, TRUE))); names(d) <- paste0(1:k, ". Pregunta ", 1:k)
  bien <- d; d[[mal]][d[[mal]] == "Raras veces"] <- "Rasas veces"; list(mal = d, bien = bien, op = op)
}
receta_union <- function(b, u) { cf <- config_vacia(b$mal); cf$columnas$tipo <- "item"
  cf$escalas <- list(list(nombre = "Prueba", prefijo = "P", items = names(b$mal), alternativas = b$op, codigos = 1:5, inversos = 2, uniones = u)); cf }
u1 <- data.frame(original = "Rasas veces", final = "Raras veces")

test_that("propone unir una alternativa mal escrita y no las que son distintas", {
  b <- base_union(); s <- sugerir_uniones(b$mal, names(b$mal))
  expect_equal(s$original, "Rasas veces"); expect_equal(s$final, "Raras veces"); expect_equal(s$items, "2"); expect_equal(s$n, sum(b$bien[[2]] == "Raras veces"))
  expect_equal(nrow(sugerir_uniones(b$bien, names(b$bien))), 0); expect_equal(nrow(sugerir_uniones(b$mal, names(b$mal), u1)), 0)
  # Opuestas que se escriben casi igual, aunque no coincidan en ningún ítem
  for (p in list(c("Totalmente de acuerdo", "Totalmente desacuerdo"), c("Satisfecho", "Insatisfecho"), c("Me gusta", "No me gusta"), c("1. Bajo", "2. Bajo")))
    expect_equal(nrow(sugerir_uniones(data.frame(a = c(p[1], "Otra"), b = c(p[2], "Otra")), c("a", "b"))), 0, info = p[1])
  # Si aparecen en la misma pregunta, son alternativas distintas
  expect_equal(nrow(sugerir_uniones(data.frame(a = c("Raras veces", "Rasas veces")), "a")), 0)
})

test_that("unir da los mismos números que si no hubiera error", {
  b <- base_union(); r <- ejecutar_limpieza(b$mal, receta_union(b, u1)); r0 <- ejecutar_limpieza(b$bien, receta_union(b, NULL))
  expect_equal(r$datos, r0$datos); expect_equal(nrow(r$no_reconocidas), 0)
  a <- detectar_alternativas(b$mal, names(b$mal), u1); expect_true(a$reconocido); expect_equal(a$tabla$respuesta, b$op)
  l <- libro_codigos(r)$`Alternativas unidas`; expect_equal(l$`Unida a`, "Raras veces"); expect_equal(l$Casos, sum(b$mal[[2]] == "Rasas veces")); expect_equal(l$`Ítems`, "P2")
  expect_null(libro_codigos(r0)$`Alternativas unidas`)
})

test_that("la unión se conserva en la configuración, el avance y el script", {
  b <- base_union(); cf <- receta_union(b, u1); f <- tempfile(fileext = ".json"); guardar_config(cf, f)
  expect_equal(ejecutar_limpieza(b$mal, leer_config(f))$datos, ejecutar_limpieza(b$mal, cf)$datos)
  s <- sugerir_clasificacion(b$mal)
  e <- completar_escala(b$mal, list(id = "e1", nombre = "Prueba", prefijo = "P", items = names(b$mal), inversos = character(), uniones = u1, distintas = "a = b")); expect_true(e$confirmado)
  avance_a_json(list(cols = s, corr = data.frame(col = character(), original = character(), final = character()), excl = list(), escalas = list(e), puntajes = list(), orden = list(),
                     calidad = list(invariables = FALSE, mahalanobis = FALSE, p = .001), visitados = 1L), f)
  y <- avance_desde_json(f, b$mal)$escalas[[1]]; expect_equal(y$uniones, u1); expect_equal(y$distintas, "a = b")
  dir <- tempfile(); dir.create(dir); openxlsx::write.xlsx(b$mal, file.path(dir, "d.xlsx")); generar_script(cf, "d.xlsx", file.path(dir, "s.R"), carpeta_motor)
  old <- setwd(dir); on.exit(setwd(old)); utils::capture.output(source("s.R", local = new.env(), encoding = "UTF-8"))
  expect_equal(as.data.frame(readxl::read_excel("df_final.xlsx")), ejecutar_limpieza(leer_formulario("d.xlsx"), cf)$datos, ignore_attr = TRUE)
  expect_true("Alternativas unidas" %in% openxlsx::getSheetNames("libro_de_codigos.xlsx"))
})
