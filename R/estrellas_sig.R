# Estrellas de significacion para las tablas de coeficientes.
#
# Al renderizar a HTML con R Markdown, pandoc interpreta un asterisco suelto
# dentro de una celda como el inicio de una lista (y "***" como una linea
# horizontal), de modo que la celda queda vacia o rota. En ese caso las
# estrellas se escriben con el caracter "asterisco operador" (U+2217), que
# se ve igual y pandoc deja tal cual. En la consola, en el Viewer de
# RStudio y en PDF se usan asteriscos normales.
estrellas_sig <- function(p) {
  etiquetas <- c("***", "**", "*", "\u00b7", " ")
  html <- isTRUE(getOption("knitr.in.progress")) &&
    isTRUE(knitr::is_html_output())
  if (html) etiquetas[1:3] <- gsub("*", "\u2217", etiquetas[1:3], fixed = TRUE)
  as.character(cut(p,
                   breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                   labels = etiquetas,
                   right  = FALSE))
}
