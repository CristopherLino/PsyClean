# Ejecutar desde la carpeta "PsiClean 3.0":  source("tests/ejecutar_pruebas.R", encoding = "UTF-8")
# Un solo grupo:  Rscript --encoding=UTF-8 tests/ejecutar_pruebas.R guia01
library(testthat)
filtro <- commandArgs(trailingOnly = TRUE)
library(shiny)   # las pantallas usan etiquetas de shiny
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
carpeta_motor <- normalizePath("R", winslash = "/")
ruta_modelos <- normalizePath("../../Modelos", winslash = "/", mustWork = FALSE)
test_dir("tests/testthat", env = globalenv(), filter = if (length(filtro)) filtro[1], stop_on_failure = TRUE)
