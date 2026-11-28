stars <- function(p) fifelse(p < .001, "***",
  fifelse(p < .01, "**", fifelse(p < .05, "*", fifelse(p < .1, ".", ""))))
