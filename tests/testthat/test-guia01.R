test_that("coincide con la guía 01 de Modelos", {
  skip_if_not(file.exists(file.path(ruta_modelos, "Funciones_APA.R")), "No está la carpeta Modelos")
  skip_if_not_installed("ThesiStats")
  suppressWarnings(suppressPackageStartupMessages(library(dplyr)))
  g <- new.env(); source(file.path(ruta_modelos, "Funciones_APA.R"), local = g, encoding = "UTF-8")
  for (semilla in 1:3) {
    d <- form_guia(semilla = semilla); mio <- ejecutar_limpieza(d, config_guia(d))
    utils::capture.output(suppressMessages({
      x <- d %>% mutate(ID = row_number() + 1L) %>% ThesiStats::rename_columns(c("Marca", "Acepto", "Edad", "Sexo"), 1:4) %>%
        ThesiStats::clean_edad("Edad") %>% filter(Acepto == "Sí, acepto.", Edad >= 18, Edad <= 30) %>% select(-Marca, -Acepto)
      x <- ThesiStats::rename_items3(x, "UWES", "ECE", "EAA", names(d)[5], names(d)[40], 17, 10, 9)
      e <- config_guia(d)$escalas
      x <- ThesiStats::process_likert_blocks(x, lapply(e, function(z) list(prefix = z$prefijo, n_items = length(z$items), start_zero = z$codigos[1] == 0, levels = z$alternativas)))
      dep <- g$depurar_casos(x, lapply(setNames(e, c("UWES", "ECE", "EAA")), nombres_items), n_invariables = 3)
      y <- ThesiStats::generate_and_apply(dep$datos, c("Vigor: UWES2, UWES4, UWES6, UWES7, UWES8, UWES9", paste0("Cansancio_emocional: ", paste0("ECE", 1:10, collapse = ", "))))
    }))
    expect_gt(nrow(dep$excluidos), 3)
    expect_setequal(dep$excluidos$ID, mio$excluidos$ID[grepl("invariables|Mahalanobis", mio$excluidos$Motivo)])
    y <- as.data.frame(y); rownames(y) <- NULL
    expect_equal(y[names(mio$datos)], mio$datos, ignore_attr = TRUE)
  }
})
