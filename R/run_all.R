# Run the whole pipeline in order. From the project root (the .Rproj folder):
#   source("R/run_all.R")
scripts <- c("01_codebook_from_qsf.R", "02_read_clean.R", "03_reshape_strata.R",
             "04_categorise.R", "05_plots.R")
for (s in scripts) {
  message("\n==== ", s, " ====")
  source(here::here("R", s), local = new.env())
}
