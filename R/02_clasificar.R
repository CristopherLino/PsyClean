# ============================================================================
# PsyClean 3.0 - PROPUESTA DE CLASIFICACIÓN DE COLUMNAS
# ============================================================================
# Todo lo que devuelve este archivo es una PROPUESTA que el usuario revisa.
# Tipos: "consentimiento", "sociodemografica", "item", "eliminar"

TIPOS_COLUMNA <- c("consentimiento", "sociodemografica", "item", "eliminar")

DICCIONARIO_NOMBRES <- c(
  "marca temporal|timestamp" = "Marca_temporal",
  "correo|e-?mail" = "Correo",
  "\\bedad\\b|cuantos anos tiene" = "Edad",
  "\\bsexo\\b" = "Sexo",
  "\\bgenero\\b" = "Genero",
  "estado civil" = "Estado_civil",
  "tipo de colegio" = "Tipo_colegio",
  "modalidad de estudio" = "Modalidad_estudio",
  "promedio (de notas|ponderado)" = "Promedio_notas",
  "departamento" = "Departamento",
  "distrito" = "Distrito",
  "provincia" = "Provincia",
  "universidad" = "Universidad",
  "carrera" = "Carrera",
  "ciclo" = "Ciclo",
  "ocupacion" = "Ocupacion",
  "grado de instruccion|nivel educativo|nivel de estudios" = "Grado_instruccion",
  "nivel socioeconomico" = "Nivel_socioeconomico",
  "religion" = "Religion",
  "tiempo de relacion" = "Tiempo_relacion",
  "nacionalidad" = "Nacionalidad"
)

PATRON_CONSENTIMIENTO <- "consentimiento|acept[oa]|acepta|acuerdo en participar|desea participar|participar voluntariamente"
PATRON_IDENTIFICACION <- "correo|e-?mail|\\bdni\\b|telefono|celular|whatsapp|nombres? y apellidos?|nombre completo|\\bapellidos?\\b"

# ¿La respuesta parece aceptar la participación? Es solo una propuesta: el usuario confirma.
# Ante una negación en cualquier parte del texto, no la propone.
parece_aceptacion <- function(x) {
  t <- sub("^\\W*([0-9]+|[a-z])\\s*[.):-]+\\s*", "", normalizar_texto(x), perl = TRUE)   # "1. Sí", "a) Acepto"
  niega <- grepl("\\bno\\b|desacuerdo|rechaz|\\btampoco\\b", t, perl = TRUE)
  !is.na(t) & !niega & grepl("^si\\b|\\bacept|de acuerdo|\\bautoriz|\\bconsient|consentimiento|\\b(deseo|quiero) participar|^yes\\b|\\bagree\\b", t, perl = TRUE)
}

# Clasifica cada columna, propone un nombre corto y agrupa los ítems en bloques
sugerir_clasificacion <- function(df) {
  n <- names(df)
  norm <- normalizar_texto(n)
  tipo <- rep("sociodemografica", length(n))
  motivo <- rep("Revisar", length(n))
  poner <- function(cond, t, m) { tipo[cond] <<- t; motivo[cond] <<- m }

  bloque <- detectar_bloques(df)
  poner(!is.na(bloque), "item", "Comparte alternativas con las preguntas vecinas")

  valores <- vapply(df, function(x) paste(utils::head(unique(normalizar_texto(x)), 6), collapse = " | "), "")
  pocos <- vapply(df, function(x) length(unique(stats::na.omit(normalizar_texto(x)))) <= 3, logical(1))
  poner(is.na(bloque) & pocos & (grepl(PATRON_CONSENTIMIENTO, norm) | grepl("acepto|no acepto|autorizo", valores)),
        "consentimiento", "Pregunta de consentimiento")
  poner(is.na(bloque) & grepl("^marca temporal|^timestamp", norm), "eliminar", "Marca temporal de Google Forms")
  poner(is.na(bloque) & tipo != "consentimiento" & grepl(PATRON_IDENTIFICACION, norm),
        "eliminar", "Dato que identifica al participante")
  poner(vapply(df, function(x) all(es_vacio(x)), logical(1)), "eliminar", "Columna vacía")
  poner(is.na(bloque) & tipo == "sociodemografica", "sociodemografica", "Dato del participante")
  bloque[tipo != "item"] <- NA

  data.frame(original = n, nuevo = sugerir_nombres(n, tipo), tipo = tipo,
             bloque = match(bloque, unique(stats::na.omit(bloque))),
             motivo = motivo, stringsAsFactors = FALSE)
}

# Bloques de ítems: 3 o más columnas seguidas que comparten alternativas.
# Se abre un bloque nuevo cuando la numeración reinicia, cambia el título de la
# cuadrícula ("Título [ítem]") o cambian las alternativas.
detectar_bloques <- function(df, min_items = 3, max_alternativas = 11) {
  n <- names(df)
  vals <- lapply(df, function(x) unique(stats::na.omit(normalizar_texto(x))))
  apto <- vapply(vals, function(v) length(v) >= 1 && length(v) <= max_alternativas, logical(1)) &
    !grepl("\\bedad\\b|^marca temporal|^timestamp", normalizar_texto(n))
  numero <- numero_item(n)
  cuad <- ifelse(grepl("^(.*)\\[.+\\]\\s*(\\(\\d+\\))?$", n), sub("\\s*\\[.*$", "", n), NA)

  bloque <- rep(NA_integer_, length(n)); actual <- 0L; vocab <- character(); ultimo <- NA; tit <- NA
  for (i in seq_along(n)) {
    if (!apto[i]) { vocab <- character(); ultimo <- NA; tit <- NA; next }
    comun <- length(intersect(vals[[i]], vocab))
    parecido <- comun / max(1, min(length(vals[[i]]), length(vocab)))
    reinicia <- !is.na(numero[i]) && !is.na(ultimo) && numero[i] <= ultimo
    otra_cuad <- !identical(cuad[i], tit) && !(is.na(cuad[i]) && is.na(tit))
    empieza_num <- !is.na(numero[i]) && is.na(ultimo) && numero[i] == 1
    if (length(vocab) == 0 || parecido < 0.6 || reinicia || otra_cuad || empieza_num) {
      actual <- actual + 1L; vocab <- character(); ultimo <- NA
    }
    bloque[i] <- actual
    vocab <- union(vocab, vals[[i]])
    if (!is.na(numero[i])) ultimo <- numero[i]
    tit <- cuad[i]
  }
  tam <- table(bloque)
  bloque[!bloque %in% as.integer(names(tam)[tam >= min_items])] <- NA
  bloque
}

# "3. Me siento..." o "Escala [3. Me siento...]" -> 3
numero_item <- function(n) {
  dentro <- ifelse(grepl("\\[", n), sub("^.*?\\[", "", n), n)
  m <- regmatches(dentro, regexpr("^\\s*[0-9]{1,3}(?=\\s*[.)\\-:])", dentro, perl = TRUE), invert = NA)
  suppressWarnings(as.integer(vapply(m, function(p) if (length(p) >= 2) trimws(p[2]) else NA_character_, "")))
}

sugerir_nombres <- function(originales, tipo = rep("sociodemografica", length(originales))) {
  # "4. ¿Cómo calificarías...?" -> sin la numeración de la pregunta
  originales <- sub("^\\s*[0-9]{1,3}\\s*[.):-]+\\s*(?=\\S)", "", originales, perl = TRUE)
  norm <- normalizar_texto(originales)
  propuesto <- vapply(seq_along(norm), function(i) {
    if (tipo[i] == "consentimiento") return("Consentimiento")
    # Solo preguntas cortas: en un enunciado largo la palabra clave puede ser casual
    if (nchar(norm[i]) <= 80) for (p in names(DICCIONARIO_NOMBRES)) {
      if (grepl(p, norm[i], perl = TRUE)) return(DICCIONARIO_NOMBRES[[p]])
    }
    nombre_valido(originales[i])
  }, "")
  sufijo <- stats::ave(seq_along(propuesto), propuesto, FUN = seq_along)
  salida <- ifelse(sufijo > 1, paste0(propuesto, "_", sufijo), propuesto)
  make.unique(salida, sep = "_")
}

# Convierte un texto en nombre de variable corto, sin tildes ni símbolos
nombre_valido <- function(x, max_palabras = 4) {
  p <- strsplit(gsub("[^a-z0-9]+", " ", normalizar_texto(x) %||% ""), " ")[[1]]
  p <- p[!is.na(p) & nzchar(p)]
  vacias <- c("el", "la", "los", "las", "de", "del", "en", "y", "a", "que", "es", "su", "tu", "con",
              "cual", "un", "una", "se", "por", "al", "usted", "actualmente")
  util <- p[!p %in% vacias]
  # Muletillas de pregunta: "¿Cómo calificarías tu rendimiento?" -> Calificarias_rendimiento
  sin <- util[!util %in% c("como", "has", "ha", "algun", "alguna", "para", "actual", "te", "este", "esta", "tus", "sus", "mi", "mis")]
  if (length(sin) >= 2) util <- sin
  if (length(util) == 0) util <- p
  if (length(util) == 0) return("Variable")
  # Hasta 4 palabras completas y 40 caracteres
  util <- utils::head(util, max_palabras)
  util <- util[seq_len(max(1, sum(cumsum(nchar(util) + 1) <= 41)))]
  s <- substr(paste(util, collapse = "_"), 1, 40)
  if (grepl("^[0-9]", s)) s <- paste0("V_", s)
  paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
}
