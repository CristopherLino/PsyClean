# Genera formulario_ejemplo.xlsx. Datos e ítems FICTICIOS, creados para practicar.
# Ejecutar desde la carpeta "PsiClean 3.0":  source("ejemplo/crear_ejemplo.R", encoding = "UTF-8")
set.seed(2026); n <- 120
responder <- function(k, op, inversos = integer()) {
  f <- rnorm(n)
  as.data.frame(lapply(seq_len(k), function(i) {
    z <- .8 * f * (if (i %in% inversos) -1 else 1) + rnorm(n, sd = .7)
    op[as.integer(cut(z, c(-Inf, qnorm(seq_len(length(op) - 1) / length(op)), Inf)))]
  }))
}
frec <- c("Nunca", "Casi nunca", "A veces", "Casi siempre", "Siempre")
acuerdo <- c("Totalmente en desacuerdo", "En desacuerdo", "De acuerdo", "Totalmente de acuerdo")
estres <- responder(8, frec, c(3, 6)); apoyo <- responder(6, acuerdo)
names(estres) <- paste0(1:8, ". ", c("Me siento sobrepasado por las tareas.", "Me cuesta dormir antes de un examen.",
  "Me siento tranquilo cuando estudio.", "Pienso que no me alcanza el tiempo.", "Me pongo tenso al entregar trabajos.",
  "Logro descansar aunque tenga pendientes.", "Me preocupo por mis notas.", "Termino el día agotado por los estudios."))
names(apoyo) <- paste0(1:6, ". ", c("Tengo compañeros con quienes puedo contar.", "Mi familia me anima a seguir estudiando.",
  "Alguien me ayuda cuando no entiendo un tema.", "Puedo hablar de mis problemas con mis amigos.",
  "Mis docentes están disponibles cuando los necesito.", "Siento que las personas cercanas me apoyan."))
estres[10, ] <- "Siempre"; apoyo[10, ] <- "Totalmente de acuerdo"        # respuestas invariables
estres[25, ] <- rep(c("Nunca", "Siempre"), 4); apoyo[25, ] <- rep(rev(acuerdo[c(1, 4)]), 3)   # patrón atípico
estres[40, 5] <- NA; apoyo[61, 2] <- NA
edad <- as.character(sample(17:29, n, TRUE, c(3, 9:4, 4, 3, 2, 2, 1, 1)))
edad[c(5, 30, 77)] <- c("20 años", "21 AÑOS", "19 años y 3 meses"); edad[52] <- "veintidós"
carrera <- sample(c("Psicología", "psicologia", "Derecho", "Enfermería", "Enfermeria", "Administración"), n, TRUE, c(9, 3, 4, 4, 1, 3))
carrera[c(8, 90)] <- c("Pscologia", "ADMINISTRACION")
ciudad <- sample(c("Lima", "lima", "Cusco", "Arequipa", "Puno"), n, TRUE, c(10, 2, 5, 4, 2)); ciudad[c(14, 66)] <- c("Cuzco", "Lima - Callao")
correo <- sprintf("persona%03d@ejemplo.com", seq_len(n)); correo[101] <- correo[33]
d <- data.frame(as.POSIXct("2026-04-06 09:00", tz = "UTC") + cumsum(sample(60:900, n, TRUE)), correo,
  sample(c("Sí, acepto participar", "No acepto participar"), n, TRUE, c(.95, .05)), edad, sample(c("Mujer", "Hombre", "Prefiero no decirlo"), n, TRUE, c(60, 37, 3)),
  carrera, ciudad, sample(c("Bajo", "Medio", "Alto"), n, TRUE, c(2, 6, 2)), check.names = FALSE)
names(d) <- c("Marca temporal", "Dirección de correo electrónico", "¿Aceptas participar en este estudio?", "¿Cuál es tu edad?", "Sexo",
              "¿Qué carrera estudias?", "¿En qué departamento vives?", "Nivel socioeconómico")
d[c(10, 25, 5, 30, 52), 3] <- "Sí, acepto participar"; d[c(10, 25), 4] <- "20"
openxlsx::write.xlsx(cbind(d, estres, apoyo), "ejemplo/formulario_ejemplo.xlsx", overwrite = TRUE)
