# Formatting helpers shared by the write-up files.
num  <- function(x, d = 2) formatC(x, format = "f", digits = d)
nz   <- function(x, d = 2) sub("^(-?)0\\.", "\\1.", num(x, d))          # no leading zero
pval <- function(p) ifelse(p < .001, "< .001", nz(p, 3))
ptxt <- function(p) ifelse(p < .001, "*p* < .001", paste("*p* =", nz(p, 3)))

# one row of an ANOVA table
aov_row <- function(env, model, effect) {
  tab <- env[[model]]$anova_table
  x <- tab[effect, ]
  list(df1 = x$`num Df`, df2 = x$`den Df`, F = x$F, p = x$`Pr(>F)`, mse = x$MSE,
       eta = x$F * x$`num Df` / (x$F * x$`num Df` + x$`den Df`))
}
f_text <- function(env, model, effect) {
  x <- aov_row(env, model, effect)
  paste0("*F*(", x$df1, ", ", x$df2, ") = ", num(x$F), ", *MSE* = ", num(x$mse), ", ",
         ptxt(x$p), ", $\\eta^2_p$ = ", nz(x$eta, 3))
}

# follow-up t-tests, using the functions defined in the analysis file
paired <- function(env, data, dv, by, factors, keep = list()) {
  data <- env$complete_ids(data, factors)
  for (k in names(keep)) data <- data[data[[k]] %in% keep[[k]], ]
  env$paired_t(data, dv, by, "")
}
between <- function(env, data, dv, factors, keep = list()) {
  data <- env$complete_ids(data, factors)
  for (k in names(keep)) data <- data[data[[k]] %in% keep[[k]], ]
  env$between_t(data, dv, "")
}
t_text <- function(x) {
  p <- suppressWarnings(as.numeric(x$p))
  paste0("*t*(", x$df, ") = ", num(x$t), ", ",
         if (is.na(p)) "*p* < .001" else ptxt(p), ", *d* = ", num(x$d))
}
m_text <- function(x, which) {
  paste0("*M* = ", num(x[[paste0("M", which)]]), ", *SD* = ", num(x[[paste0("SD", which)]]))
}

# mean and SD of person averages for one level of a factor (complete cases)
level_text <- function(env, data, dv, factors, keep) {
  data <- env$complete_ids(data, factors)
  for (k in names(keep)) data <- data[data[[k]] %in% keep[[k]], ]
  y <- tapply(data[[dv]], as.character(data$id), mean)
  paste0("*M* = ", num(mean(y)), ", *SD* = ", num(sd(y)))
}
