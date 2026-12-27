test_that("la configuración guardada y el script dan el mismo resultado", {
  dir <- tempfile("repro"); dir.create(dir)
  d <- form_guia(); openxlsx::write.xlsx(d, file.path(dir, "form.xlsx"))
  crudo <- leer_formulario(file.path(dir, "form.xlsx")); cf <- config_guia(crudo); cf$escalas[[1]]$inversos <- c(3, 5)
  base <- ejecutar_limpieza(crudo, cf)
  j <- file.path(dir, "c.json"); guardar_config(cf, j)
  expect_equal(ejecutar_limpieza(crudo, leer_config(j))$datos, base$datos)
  s <- file.path(dir, "limpieza.R"); generar_script(cf, "form.xlsx", s, carpeta_motor)
  viejo <- setwd(dir); on.exit(setwd(viejo))
  out <- system2(file.path(R.home("bin"), "Rscript"), c("--encoding=UTF-8", "limpieza.R"), stdout = TRUE, stderr = TRUE)
  expect_true(file.exists("df_final.xlsx"), info = paste(out, collapse = "\n"))
  expect_equal(as.data.frame(readxl::read_excel("df_final.xlsx")), base$datos, ignore_attr = TRUE)
})

