# ============================================================================
# TEXTOS DE AYUDA
# ============================================================================
AYUDAS <- list(
  list("Descarga tus respuestas desde Google Forms: pestaña Respuestas, ícono de Hojas de cálculo y, allí, Archivo, Descargar, Microsoft Excel.",
       "No edites el archivo antes de subirlo. PsyClean trabaja sobre una copia.",
       "Si es tu primera vez, prueba con los datos de ejemplo."),
  list(tagList(strong("Consentimiento: "), "la pregunta donde aceptan participar. Sirve para filtrar y no queda en la base final."),
       tagList(strong("Dato del participante: "), "edad, sexo, carrera y otras características."),
       tagList(strong("Ítem de escala: "), "las preguntas de tus cuestionarios. Se nombran en el paso 4."),
       tagList(strong("Eliminar: "), "lo que no necesitas. Proponemos aquí correos, nombres y documentos para proteger la identidad de los participantes.")),
  list(tagList(strong("Edad: "), "\u201c18 años\u201d se convierte en 18. Solo verás aquí las respuestas que no pudimos interpretar."),
       tagList(strong("Respuestas abiertas: "), "une las distintas formas de escribir lo mismo, como \u201cpsicologia\u201d y \u201cPsicología\u201d."),
       tagList(strong("Criterios de exclusión: "), "define quién queda en tu muestra. Se aplican en orden y verás cuántos casos pierde cada uno."),
       "Usa los criterios que declaraste en tu proyecto, no los que convengan a los resultados."),
  list("Crea una escala por cada cuestionario, aunque tenga varias dimensiones. Las dimensiones se definen en el paso 7.",
       "El prefijo es una sigla corta. Si escribes AUT, los ítems serán AUT1, AUT2, AUT3\u2026",
       "Los ítems se numeran en el orden en que aparecen en el formulario."),
  list("Revisa que las alternativas vayan de menor a mayor. El número de la izquierda es el que tendrá cada respuesta.",
       tagList(strong("Unir: "), "si un ítem dice \u201cRasas veces\u201d y los demás \u201cRaras veces\u201d, únelas para que reciban el mismo número. Queda anotado en el libro de códigos."),
       tagList(strong("Alternativas propias: "), "en algunas escalas cortas cada pregunta tiene sus propias respuestas. Elige \u201cCada ítem tiene sus propias alternativas\u201d y ordénalas ítem por ítem."),
       "Consulta en el manual si la puntuación empieza en 0 o en 1.",
       tagList(strong("Ítem inverso: "), "está redactado en sentido contrario. En una escala de estrés, \u201cme siento tranquilo\u201d es inverso: de 1 a 5, un 5 pasa a ser 1.")),
  list(tagList(strong("Respuestas invariables: "), "marcar siempre la misma opción puede indicar que la persona no leyó las preguntas."),
       tagList(strong("Mahalanobis: "), "mide qué tan distinto es el conjunto de respuestas de una persona respecto al resto. Necesita más casos que ítems."),
       "Que un caso aparezca aquí no significa que debas excluirlo. Si lo excluyes, infórmalo en tu tesis."),
  list("Crea un puntaje total, uno por dimensión, o ambos. El manual indica qué ítems corresponden a cada dimensión.",
       "Puedes escribir los números de los ítems: 2, 4, 6-9 marca el 2, el 4 y del 6 al 9.",
       tagList(strong("Ítems vacíos: "), "verás quién dejó preguntas sin responder y cuáles. Puedes dejarlo sin ese puntaje, calcularlo con lo que respondió o excluirlo."),
       "Usa suma o promedio según las normas de tu instrumento."),
  list("Descarga el .zip para tener todo junto.",
       "El libro de códigos muestra cómo se llamaba cada pregunta y qué número recibió cada respuesta. Guárdalo con tu base.",
       "El script de R repite la misma limpieza y sirve como respaldo de tu procedimiento."))

ayuda_paso <- function(n) tags$details(class = "ayuda", tags$summary("¿Qué hago en este paso?"), tags$ul(lapply(AYUDAS[[n]], tags$li)))

# Etiqueta con una explicación corta al pasar el cursor o enfocar con el teclado
con_ayuda <- function(etiqueta, texto) tagList(etiqueta, bslib::tooltip(
  tags$span(class = "signo", tabindex = "0", role = "button", `aria-label` = paste("Ayuda:", etiqueta), "?"), texto))
