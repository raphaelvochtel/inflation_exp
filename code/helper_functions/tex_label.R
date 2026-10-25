# Makes a text label safe for LaTeX tables: "<" and ">" are typeset in math mode (in the default font encoding a text
# "<" appears as an inverted exclamation mark).
tex_label <- function(x) {
  gsub(">", "$>$", gsub("<", "$<$", x, fixed = TRUE), fixed = TRUE)
}
