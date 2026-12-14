# =============================================================================
# 01_codebook_from_qsf.R
# Build a codebook (question ID x answer code -> label) from the Qualtrics .qsf.
#
# The CSV export stores multiple-choice answers as numeric codes ("12", or
# "1,9" for select-all). The .qsf holds the text of every choice, so we read it
# once here and use it to label the data in 04_categorise.R.
#
# Input : data/raw/*.qsf
# Output: data/processed/codebook.rds / .csv  (qid, export_tag, code, label)
# =============================================================================

source(here::here("R", "00_setup.R"))

strip_html <- function(x) {
  x |>
    str_replace_all("<[^>]+>", " ") |>
    str_replace_all("&nbsp;", " ") |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&lt;", "<") |>
    str_replace_all("&gt;", ">") |>
    str_squish()
}

# Turn a Qualtrics Choices/Answers block (named list or array) into a tibble of
# export code + label, applying RecodeValues when the question has them.
choices_to_tbl <- function(choices, recode = NULL) {
  if (is.null(choices) || length(choices) == 0) return(NULL)
  ids <- names(choices)
  if (is.null(ids)) ids <- as.character(seq_along(choices))
  labels <- map_chr(choices, \(ch) {
    d <- ch$Display
    if (is.null(d)) NA_character_ else strip_html(as.character(d))
  })
  codes <- ids
  if (!is.null(recode) && length(recode) > 0) {
    rc <- unlist(recode)
    codes <- ifelse(ids %in% names(rc), rc[ids], ids)
  }
  tibble(choice_id = ids, code = as.character(codes), label = labels)
}

build_codebook <- function(qsf_path) {
  qsf <- jsonlite::fromJSON(qsf_path, simplifyVector = FALSE)
  questions <- keep(qsf$SurveyElements, \(el) identical(el$Element, "SQ"))

  map_dfr(questions, \(el) {
    p <- el$Payload
    base <- tibble(
      qid           = p$QuestionID,
      export_tag    = p$DataExportTag %||% NA_character_,
      question_type = p$QuestionType %||% NA_character_,
      selector      = p$Selector %||% NA_character_,
      question      = strip_html(p$QuestionText %||% "")
    )
    # Matrix questions export the *answer* (column) codes; everything else
    # exports the choice codes.
    is_matrix <- identical(p$QuestionType, "Matrix")
    tbl <- if (is_matrix) {
      choices_to_tbl(p$Answers, p$RecodeValues)
    } else {
      choices_to_tbl(p$Choices, p$RecodeValues)
    }
    if (is.null(tbl)) return(NULL)
    bind_cols(base[rep(1, nrow(tbl)), ], tbl)
  })
}

if (is.na(raw_qsf_path)) {
  warning("No .qsf file in data/raw/. Answers will stay as numeric codes ",
          "until you add one and re-run this script.")
  codebook <- tibble(qid = character(), export_tag = character(),
                     question_type = character(), selector = character(),
                     question = character(), choice_id = character(),
                     code = character(), label = character())
} else {
  codebook <- build_codebook(raw_qsf_path)
  message("Codebook: ", n_distinct(codebook$qid), " questions, ",
          nrow(codebook), " answer labels.")
}

saveRDS(codebook, file.path(dir_processed, "codebook.rds"))
write_csv(codebook, file.path(dir_processed, "codebook.csv"))
