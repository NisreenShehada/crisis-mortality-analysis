# =============================================================================
# 02_read_clean.R
# Read the Qualtrics CSV export, tidy it, and choose one extraction per paper.
#
# The Qualtrics "legacy" CSV has three header rows:
#   row 1 = column name (e.g. C2, 3_L14, 2_V1.6_c1_4_1)
#   row 2 = question text
#   row 3 = ImportId (e.g. {"ImportId":"QID259"}), which links a column to the
#           .qsf question and, for value tables, to the cause (x1..x40, x41).
# We keep rows 1 and 3 as a column dictionary and read the data from row 4.
#
# Outputs (data/processed/):
#   column_dictionary.rds  one row per CSV column
#   responses.rds          all finished responses, personal fields removed
#   papers.rds             one row per paper (selected extraction) - main data
#   duplicates.rds         papers extracted more than once (for agreement checks)
# =============================================================================

source(here::here("R", "00_setup.R"))

list.files(here::here("data", "raw"))
raw_csv_path <- list.files(here::here("data", "raw"), pattern = "csv", full.names = TRUE, ignore.case = TRUE)[1]

# ---- 1. Header rows -> column dictionary --------------------------------------
hdr <- read_csv(raw_csv_path, col_names = FALSE, n_max = 3,
                col_types = cols(.default = col_character()),
                progress = FALSE, name_repair = "minimal")
col_dict <- tibble(
  col       = unlist(hdr[1, ], use.names = FALSE),
  question  = unlist(hdr[2, ], use.names = FALSE),
  import_id = str_match(unlist(hdr[3, ], use.names = FALSE), '"ImportId":"([^"]+)"')[, 2]
) |>
  mutate(
    # Strata are a Qualtrics loop: columns start with the stratum number.
    stratum = as.integer(str_match(col, "^(\\d+)_")[, 2]),
    field   = if_else(is.na(stratum), col, str_remove(col, "^\\d+_")),
    qid     = str_match(import_id, "^(?:\\d+_)?(QID\\d+)")[, 2]
  )

# Value tables, e.g. 3_V1.6_c2_5_1:
#   stratum 3, metric V1 (number of deaths), breakdown category 2,
#   table row 5, column 1 (1 = value, 2 = lower bound, 3 = upper bound).
# The table row is identified by the ImportId's x-number: x41 is all-cause
# mortality and x1..x40 are the causes listed in M10_1..M10_40.
val_pat <- "^(\\d+)_(V\\d)\\.\\d+(?:_c(\\d))?_(\\d+)_(\\d)$"
col_dict <- col_dict |>
  mutate(
    is_value   = str_detect(col, val_pat),
    metric_code = if_else(is_value, str_match(col, val_pat)[, 3], NA_character_),
    category   = as.integer(str_match(col, val_pat)[, 4]),
    cause_code = as.integer(str_match(import_id, "_x(\\d+)_\\d$")[, 2]),
    value_part = c("value", "lower", "upper")[as.integer(str_match(col, val_pat)[, 6])]
  )
saveRDS(col_dict, file.path(dir_processed, "column_dictionary.rds"))

# ---- 2. Data --------------------------------------------------------------------
raw <- read_csv(raw_csv_path, col_names = col_dict$col, skip = 3,
                col_types = cols(.default = col_character()),
                progress = FALSE, name_repair = "minimal",
                na = c("", "NA"))
message("Read ", nrow(raw), " responses x ", ncol(raw), " columns.")

# Drop personal / tracking fields we never analyse (keeps the repo shareable).
drop_cols <- c("IPAddress", "RecipientLastName", "RecipientFirstName",
               "RecipientEmail", "ExternalReference", "LocationLatitude",
               "LocationLongitude", "DistributionChannel", "UserLanguage",
               "A2")
raw <- raw |> select(-any_of(drop_cols))

# Drop columns that are empty in every response (most of the 15 x 41 x 3 value
# grid). This shrinks ~92,000 columns to a few thousand.
non_empty <- vapply(raw, \(x) any(!is.na(x) & str_trim(x) != ""), logical(1))
raw <- raw[, non_empty]
message("Kept ", ncol(raw), " non-empty columns.")

# ---- 3. Response-level tidying ---------------------------------------------------
responses <- raw |>
  mutate(
    across(everything(), na_if_blank),
    finished      = Finished == "1",
    recorded_date = as.POSIXct(RecordedDate, tz = "UTC"),
    duration_min  = as.numeric(`Duration (in seconds)`) / 60,
    rec_number    = str_trim(A3),
    extractor     = A1,
    extractor_type = case_when(
      str_detect(extractor, regex("adjudicated", ignore_case = TRUE)) ~ "AI adjudicated",
      str_detect(extractor, regex("^Claude", ignore_case = TRUE))     ~ "AI single",
      TRUE                                                            ~ "Human"
    ),
    # A paper reached data extraction if at least one stratum was entered.
    n_strata  = rowSums(!is.na(across(matches("^\\d+_L14$")))),
    extracted = n_strata > 0
  ) |>
  relocate(ResponseId, rec_number, extractor, extractor_type, finished,
           recorded_date, extracted, n_strata)

message(sum(!responses$finished), " unfinished responses dropped.")
responses <- responses |> filter(finished)

# ---- 4. One extraction per paper ---------------------------------------------------
responses <- responses |>
  group_by(rec_number) |>
  mutate(n_extractions = n()) |>
  arrange(match(extractor_type, extractor_priority), desc(recorded_date),
          .by_group = TRUE) |>
  mutate(selected = row_number() == 1) |>
  ungroup()

papers     <- responses |> filter(selected)
duplicates <- responses |> filter(n_extractions > 1)

message(nrow(papers), " papers (", sum(papers$extracted),
        " with mortality data extracted); ",
        n_distinct(duplicates$rec_number), " papers extracted more than once.")

saveRDS(responses,  file.path(dir_processed, "responses.rds"))
saveRDS(papers,     file.path(dir_processed, "papers.rds"))
saveRDS(duplicates, file.path(dir_processed, "duplicates.rds"))

papers |>
  count(extractor_type, extracted, name = "papers") |>
  write_csv(file.path(dir_tables, "papers_by_extractor.csv"))

