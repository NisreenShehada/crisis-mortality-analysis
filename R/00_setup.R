# =============================================================================
# 00_setup.R
# Packages, paths and shared helpers for the Chapter 1 scoping review analysis
# (causes of mortality in humanitarian crises; protocol: Christen et al., 2026).
#
# Every other script starts with source(here::here("R", "00_setup.R")).
# =============================================================================

pkgs <- c("dplyr", "tidyr", "readr", "stringr", "purrr", "tibble",
          "forcats", "ggplot2", "scales", "jsonlite", "here")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Please install: ", paste(missing, collapse = ", "),
       "\n  install.packages(c(\"", paste(missing, collapse = "\", \""), "\"))")
}
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr)
  library(purrr); library(tibble); library(forcats); library(ggplot2)
  library(scales); library(here)
})

# ---- Paths ------------------------------------------------------------------
dir_raw       <- here("data", "raw")        # Qualtrics CSV + .qsf (not committed)
dir_lookup    <- here("data", "lookup")     # hand-edited lookup tables (committed)
dir_processed <- here("data", "processed")  # outputs of scripts 01-04 (.rds/.csv)
dir_figures   <- here("output", "figures")
dir_tables    <- here("output", "tables")
for (d in c(dir_processed, dir_figures, dir_tables)) dir.create(d, FALSE, TRUE)

# Most recent export of each type in data/raw/ (override by setting these
# variables before sourcing a script if you need a specific file).
latest_file <- function(pattern) {
  f <- list.files(dir_raw, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (length(f) == 0) return(NA_character_)
  f[which.max(file.mtime(f))]
}
if (!exists("raw_csv_path")) raw_csv_path <- latest_file("\\.csv$")
if (!exists("raw_qsf_path")) raw_qsf_path <- latest_file("\\.qsf$")

# ---- Analysis settings --------------------------------------------------------
# The pilot responses were for testing the form only. While this is TRUE every
# figure carries a caption saying so. Set to FALSE once real extraction is done.
is_pilot <- TRUE
pilot_caption <- "Pilot extraction data (form testing only): illustrates the pipeline, not for inference."

# When a paper was extracted more than once, which extraction is kept for the
# main analysis (first match wins; ties go to the most recent response).
extractor_priority <- c("Human", "AI adjudicated", "AI single")

# Deaths before this year are only baselines for comparison (protocol rule).
study_start_year <- 2015

# Lookup tables for the 11 metric families in the value tables (form section V).
metric_lookup <- tribble(
  ~metric_code, ~metric,                 ~metric_short,
  "V1",         "Number of deaths",       "Deaths (n)",
  "V2",         "Percentage of deaths",   "Deaths (%)",
  "V3",         "Mortality rate",         "Rate",
  "V4",         "Risk of death",          "Risk",
  "V5",         "Ratio comparing groups", "Ratio",
  "V6",         "Excess deaths",          "Excess",
  "V7",         "Missing persons",        "Missing",
  "V8",         "Other mortality metric", "Other"
)

# ---- Plot style ----------------------------------------------------------------
# Colour-blind-checked categorical slots (use in this order, max ~3 per chart).
pal <- c(blue = "#257de0", orange = "#f47230", aqua = "#00b894",
         yellow = "#f2a600", grey = "#8c8c8c")
col_main <- pal[["blue"]]

theme_review <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
      axis.ticks         = element_blank(),
      plot.title         = element_text(face = "bold", size = rel(1.1)),
      plot.title.position = "plot",
      plot.caption       = element_text(colour = "grey45", hjust = 0, size = rel(0.75)),
      plot.caption.position = "plot",
      legend.position    = "top",
      legend.justification = "left",
      strip.text         = element_text(face = "bold", hjust = 0)
    )
}

review_caption <- function(extra = NULL) {
  paste(c(extra, if (is_pilot) pilot_caption), collapse = "\n")
}

save_fig <- function(plot, name, width = 7, height = 5) {
  ggsave(file.path(dir_figures, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  # cairo_pdf keeps non-ASCII author names (e.g. Kıratlı) intact.
  ggsave(file.path(dir_figures, paste0(name, ".pdf")), plot,
         width = width, height = height, bg = "white",
         device = if (capabilities("cairo")) cairo_pdf else "pdf")
  invisible(plot)
}

# ---- Small helpers ------------------------------------------------------------
na_if_blank <- function(x) { x <- str_trim(x); x[x == ""] <- NA_character_; x }
as_num <- function(x) suppressWarnings(as.numeric(str_remove_all(x, "[,\\s]")))

message("Setup done. CSV: ", basename(raw_csv_path),
        " | QSF: ", ifelse(is.na(raw_qsf_path), "not found (labels will be codes)",
                           basename(raw_qsf_path)))
