# Formularios FICTICIOS
form_simple <- function() data.frame(
  `Marca temporal` = as.POSIXct("2026-05-01 10:00", tz = "UTC") + 1:6,
  `¿Acepta participar en el estudio?` = c("Sí, acepto.", "Sí, acepto.", "No acepto", "Sí, acepto.", "Sí, acepto.", NA),
  `Edad` = c("18 años", "9 años", "25", "veinte", "30", "22"),
  `¿En qué departamento vive?` = c("Apurimac", "Apurímac", "Lima", "Apurimac - Grau", "Lima", "lima "),
  `1. Me siento bien` = c("Nunca", "siempre", "A veces", "Siempre ", "A VECES", "Nunca"),
  `2. Me siento mal` = c("Siempre", "Nunca", "A veces", "Nunca", "Tal vez", "Nunca"),
  `3. Duermo bien` = c("Nunca", "A veces", "A veces", "Siempre", NA, "Nunca"),
  check.names = FALSE, stringsAsFactors = FALSE)

config_simple <- function(df = form_simple()) {
  cf <- config_vacia(df)
  cf$escalas <- list(list(nombre = "Bienestar", prefijo = "BI", items = names(df)[5:7],
    alternativas = c("Nunca", "Casi nunca", "A veces", "Casi siempre", "Siempre"), codigos = 1:5, inversos = 2))
  cf
}

# Mismo diseño que la guía 01: 15 columnas iniciales y tres escalas (17, 10 y 9 ítems)
form_guia <- function(n = 260, semilla = 1) {
  set.seed(semilla)
  lik <- function(k, op) {
    f <- rnorm(n)
    as.data.frame(lapply(seq_len(k), function(i) op[as.integer(cut(.6 * f + rnorm(n, sd = .8), c(-Inf, qnorm(seq_len(length(op) - 1) / length(op)), Inf)))]))
  }
  o1 <- c("Nunca", "Casi nunca", "Algunas veces", "Regularmente", "Bastantes veces", "Casi siempre", "Siempre")
  o2 <- c("Raras veces", "Pocas veces", "Algunas veces", "Con frecuencia", "Siempre")
  o3 <- c("Nunca", "Algunas veces", "Bastantes veces", "Siempre")
  a <- lik(17, o1); b <- lik(10, o2); c3 <- lik(9, o3)
  names(a) <- paste0(1:17, ". Pregunta de compromiso ", letters[1:17])
  names(b) <- paste0(1:10, ". Pregunta de cansancio ", letters[1:10])
  names(c3) <- paste0(1:9, ". Pregunta de autoeficacia ", letters[1:9])
  a[1:3, ] <- "Siempre"; b[1:3, ] <- "Siempre"; c3[1:3, ] <- "Siempre"        # invariables
  a[4, ] <- rep(c("Nunca", "Siempre"), length.out = 17)                        # atípico
  b[4, ] <- rep(c("Raras veces", "Siempre"), length.out = 10)
  s <- data.frame(`Marca temporal` = as.character(as.POSIXct("2026-05-01", tz = "UTC") + seq_len(n)),
    `¿Acepta participar?` = sample(c("Sí, acepto.", "No acepto."), n, TRUE, c(.95, .05)),
    `¿Cuál es su edad?` = paste0(sample(17:32, n, TRUE), sample(c("", " años", " AÑOS"), n, TRUE)),
    `Sexo` = sample(c("Hombre", "Mujer"), n, TRUE), check.names = FALSE)
  s[1:4, 2] <- "Sí, acepto."; s[1:4, 3] <- "20"
  cbind(s, a, b, c3)
}
config_guia <- function(df) {
  it <- names(df)[5:40]
  list(columnas = data.frame(original = names(df), nuevo = c("Marca", "Acepto", "Edad", "Sexo", it),
                             tipo = c("eliminar", "consentimiento", "sociodemografica", "sociodemografica", rep("item", 36))),
    edad = "Edad", correcciones = data.frame(variable = character(), original = character(), final = character()),
    exclusiones = list(list(tipo = "categoria", variable = "Acepto", valores = "Sí, acepto."),
                       list(tipo = "rango", variable = "Edad", min = 18, max = 30)),
    escalas = list(
      list(nombre = "Compromiso", prefijo = "UWES", items = it[1:17], codigos = 0:6, alternativas = c("Nunca", "Casi nunca", "Algunas veces", "Regularmente", "Bastantes veces", "Casi siempre", "Siempre")),
      list(nombre = "Cansancio", prefijo = "ECE", items = it[18:27], codigos = 1:5, alternativas = c("Raras veces", "Pocas veces", "Algunas veces", "Con frecuencia", "Siempre")),
      list(nombre = "Autoeficacia", prefijo = "EAA", items = it[28:36], codigos = 1:4, alternativas = c("Nunca", "Algunas veces", "Bastantes veces", "Siempre"))),
    calidad = list(invariables = TRUE, n_invariables = 3, mahalanobis = TRUE, p = .001),
    puntajes = list(list(nombre = "Vigor", items = paste0("UWES", c(2, 4, 6, 7, 8, 9)), metodo = "suma"),
                    list(nombre = "Cansancio_emocional", items = paste0("ECE", 1:10), metodo = "suma")))
}
