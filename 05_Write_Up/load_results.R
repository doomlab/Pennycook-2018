# Runs the code chunks of an analysis file and returns its objects, so the write-up
# files take their numbers from the analysis instead of retyping them.
#   exclude       apply the original study's exclusions (final analysis only)
#   preregistered run the preregistration code on the final data, for comparison
load_results <- function(exclude = FALSE, preregistered = FALSE) {
  analysis <- if (preregistered) {
    "../03_PreRegistration/pennycook_prereg.Rmd"
  } else {
    "../04_Data_Analyses/pennycook_final.Rmd"
  }
  lines <- readLines(analysis, encoding = "UTF-8")
  starts <- grep("^```\\{r", lines)
  ends <- grep("^```\\s*$", lines)
  code <- unlist(lapply(starts, function(s) lines[(s + 1):(min(ends[ends > s]) - 1)]))

  if (preregistered) {
    # the preregistration loads simulated data; swap in the collected data
    hit <- grep("^df <- import\\(", code)
    stopifnot(length(hit) == 1)
    code[hit] <- 'df <- import("Pennycook Replication_October 7, 2026_21.20.sav")'
  }

  env <- new.env(parent = globalenv())
  env$params <- list(apply_exclusions = exclude)
  old_opts <- knitr::opts_chunk$get()
  old_wd <- getwd()
  setwd("../04_Data_Analyses")
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    setwd(old_wd)
    knitr::opts_chunk$restore(old_opts)
  })
  invisible(utils::capture.output(suppressWarnings(suppressMessages(
    eval(parse(text = code, encoding = "UTF-8"), envir = env)
  ))))
  env
}
