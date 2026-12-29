# Escala corta FICTICIA en la que cada pregunta tiene sus propias alternativas
OPC <- list(c("Nada", "Poco", "Algo", "Bastante", "Muchísimo"), c("Nada satisfecho", "Poco satisfecho", "Algo satisfecho", "Bastante satisfecho", "Muy satisfecho"),
            c("Muy mala", "Mala", "Término medio", "Buena", "Muy buena"), c("Ninguno", "Pocos", "Algunos", "Bastantes", "Muchos"), c("Nada", "Poco", "Algo", "Bastante", "Muchísimo"))
base_ras <- function(numeros = FALSE, n = 120) {
  set.seed(8); cod <- sapply(1:5, function(i) sample(c(1:5, rep(NA, i == 5)), n, TRUE)); cod[cod[, 3] %in% 1, 3] <- 2   # nadie marca "Muy mala"
  d <- as.data.frame(lapply(1:5, function(i) { t <- OPC[[i]][cod[, i]]; if (numeros) ifelse(is.na(t), NA, paste0(cod[, i], ". ", t)) else t }))
  names(d) <- paste("Pregunta", letters[1:5]); list(d = d, cod = cod)
}
crear_ras <- function(d) completar_escala(d, list(id = "e1", nombre = "RAS", prefijo = "RAS", items = names(d), inversos = names(d)[4]))
receta_ras <- function(d, e) { cf <- config_vacia(d); cf$columnas$tipo <- "item"; cf$edad <- NULL
  cf$escalas <- list(c(list(nombre = "RAS", prefijo = "RAS", items = names(d), inversos = 4L), grupos_a_motor(e, names(d))))
  cf$puntajes <- list(list(nombre = "Total", items = paste0("RAS", 1:5), metodo = "suma", max_vacios = 0)); cf }
ac <- function(.d, .e, ...) { r <- editar_grupo(.d, .e, list(...)); expect_null(r$error); r$e }
esperado <- function(cod) { cod[, 4] <- 6 - cod[, 4]; cbind(cod, rowSums(cod)) }
igual <- function(r, cod) expect_equal(unname(as.matrix(r$datos[c(paste0("RAS", 1:5), "Total")])), unname(esperado(cod)), ignore_attr = TRUE)

test_that("sospecha solo cuando los ítems casi no comparten respuestas", {
  expect_true(parece_por_item(base_ras()$d, names(base_ras()$d))); expect_true(parece_por_item(base_ras(TRUE)$d, names(base_ras()$d)))
  comun <- as.data.frame(lapply(1:6, function(i) sample(OPC[[1]], 12, TRUE))); expect_false(parece_por_item(comun, names(comun)))
  num <- as.data.frame(lapply(1:5, function(i) sample(1:5, 30, TRUE))); expect_false(parece_por_item(num, names(num)))
  comun[1:2, 1] <- "Muchisimoo"; expect_false(parece_por_item(comun, names(comun)))
  g <- form_guia(); s <- sugerir_clasificacion(g); for (b in unique(na.omit(s$bloque))) expect_false(parece_por_item(g, s$original[which(s$bloque == b)]))
})

test_that("con números usa los del formulario sin ordenar nada", {
  b <- base_ras(TRUE); e <- crear_ras(b$d); expect_true(e$sospecha); expect_false(e$confirmado)
  e$por_item <- TRUE; e <- completar_escala(b$d, e); expect_true(e$confirmado); expect_length(e$grupos, 4)
  r <- ejecutar_limpieza(b$d, receta_ras(b$d, e)); igual(r, b$cod); expect_equal(nrow(r$no_reconocidas), 0)
})

test_that("sin números pide confirmar y no deja correr los códigos", {
  b <- base_ras(); d <- b$d; e <- crear_ras(d); e$por_item <- TRUE; e <- completar_escala(d, e)
  expect_equal(e$n_opciones, 5); expect_false(e$confirmado); expect_error(ejecutar_limpieza(d, receta_ras(d, e)), "falta confirmar las alternativas de RAS1")
  expect_equal(lengths(lapply(e$grupos, `[[`, "items")), c(2, 1, 1, 1))
  k <- 3; expect_equal(e$grupos[[k]]$faltantes, "Muy mala"); expect_match(editar_grupo(d, e, list(op = "confirmar", g = k))$error, "5 alternativas"); expect_equal(ac(d, e, op = "completar", g = k)$grupos[[k]]$alternativas, OPC[[3]])
  e <- ac(d, e, op = "pegar", g = k, texto = "1. Muy mala\n2. Mala\n3. Término medio\n4. Buena\n5. Muy buena"); expect_equal(e$grupos[[k]]$alternativas, OPC[[3]])
  e <- ac(d, e, op = "pegar", g = 1, texto = paste(OPC[[1]], collapse = "\n"))
  for (g in 1:4) { expect_false(e$confirmado); e <- ac(d, e, op = "confirmar", g = g) }
  expect_true(e$confirmado); cf <- receta_ras(d, e); r <- ejecutar_limpieza(d, cf); igual(r, b$cod)
  # Mover una alternativa obliga a confirmar otra vez
  z <- ac(d, e, op = "mover", g = 2, i = 1, d = 1); expect_false(z$confirmado)
  z <- ac(d, e, op = "separar", g = 1); expect_length(z$grupos, 5); expect_false(z$confirmado)
  # Desde 0
  e0 <- e; e0$inicio <- "0"; expect_equal(ejecutar_limpieza(d, receta_ras(d, e0))$datos$RAS4, r$datos$RAS4 - 1)
  a <- libro_codigos(r)$Alternativas; expect_equal(nrow(a), 20); expect_equal(a$`Código si es inverso`[a$`Ítems` == "RAS4"], as.character(5:1)); expect_equal(unique(a$`Ítems`)[1], "RAS1, RAS5")
  # Configuración, avance y script
  f <- tempfile(fileext = ".json"); guardar_config(cf, f); expect_equal(ejecutar_limpieza(d, leer_config(f))$datos, r$datos)
  for (x in list(e, crear_ras(d))) {
    s <- sugerir_clasificacion(d); s$tipo <- "item"
    avance_a_json(list(cols = s, corr = data.frame(col = character(), original = character(), final = character()), excl = list(), escalas = list(x), puntajes = list(), orden = list(), calidad = list(invariables = FALSE, mahalanobis = FALSE, p = .001), visitados = 1L), f)
    y <- avance_desde_json(f, d)$escalas[[1]]; expect_equal(y$confirmado, x$confirmado); expect_equal(isTRUE(y$sospecha), isTRUE(x$sospecha))
    if (isTRUE(x$por_item)) expect_equal(ejecutar_limpieza(d, receta_ras(d, y))$datos, r$datos)
  }
  dir <- tempfile(); dir.create(dir); openxlsx::write.xlsx(d, file.path(dir, "d.xlsx")); generar_script(cf, "d.xlsx", file.path(dir, "s.R"), carpeta_motor)
  old <- setwd(dir); on.exit(setwd(old)); utils::capture.output(suppressMessages(source("s.R", local = new.env(), encoding = "UTF-8")))
  expect_equal(as.data.frame(readxl::read_excel("df_final.xlsx"))$Total, r$datos$Total)
})

test_that("el mismo número con textos distintos se explica", {
  b <- base_ras(TRUE); e <- crear_ras(b$d); cf <- receta_ras(b$d, within(e, por_item <- TRUE) |> (\(x) completar_escala(b$d, x))())
  cf$escalas[[1]]$grupos <- NULL; cf$escalas[[1]]$alternativas <- e$alternativas; cf$escalas[[1]]$codigos <- numero_alternativa(normalizar_texto(e$alternativas))
  expect_error(ejecutar_limpieza(b$d, cf), "tienen el mismo número")
})

test_that("un avance anterior a esta opción abre y pregunta por las alternativas", {
  d <- base_ras(TRUE)$d; e <- crear_ras(d); e$sospecha <- NULL; e$confirmado <- TRUE; s <- sugerir_clasificacion(d); s$tipo <- "item"; f <- tempfile(fileext = ".json")
  avance_a_json(list(cols = s, corr = data.frame(col = character(), original = character(), final = character()), excl = list(), escalas = list(e), puntajes = list(), orden = list(), calidad = list(invariables = FALSE, mahalanobis = FALSE, p = .001), visitados = 1L), f)
  y <- avance_desde_json(f, d)$escalas[[1]]; expect_true(y$sospecha); expect_false(y$confirmado); expect_equal(y$inversos, e$inversos)
})
