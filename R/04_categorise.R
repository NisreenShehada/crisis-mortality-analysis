# =============================================================================
# 04_categorise.R
# Turn answer codes into labels and group causes, settings and periods.
#
#   * Multiple-choice codes -> labels using the .qsf codebook (script 01).
#     Select-all answers ("1,9") become "label A; label B".
#   * Causes of death, entered in each paper's own wording, are mapped to broad
#     cause groups with the editable lookup data/lookup/cause_groups.csv
#     (regular expressions, first match wins). Check
#     output/tables/cause_group_mapping.csv after every run and edit the lookup.
#   * Strata whose deaths all fall before 2015 are flagged as baselines.
#
# Outputs (data/processed/): papers_labelled.rds, strata_labelled.rds,
#                            values_categorised.rds (+ .csv)
# =============================================================================

source(here::here("R", "00_setup.R"))

codebook <- readRDS(file.path(dir_processed, "codebook.rds"))
col_dict <- readRDS(file.path(dir_processed, "column_dictionary.rds"))
papers   <- readRDS(file.path(dir_processed, "papers.rds"))
strata   <- readRDS(file.path(dir_processed, "strata.rds"))
values   <- readRDS(file.path(dir_processed, "values.rds"))

has_codebook <- nrow(codebook) > 0
if (!has_codebook) {
  warning("Codebook is empty (no .qsf yet): coded answers are shown as 'Code n'.")
}

# ---- 1. Code -> label helpers --------------------------------------------------------
qid_of <- function(tag) {
  q <- col_dict$qid[col_dict$field == tag & (is.na(col_dict$stratum) | col_dict$stratum == 1)]
  q <- unique(na.omit(q))
  if (length(q) == 0) NA_character_ else q[1]
}

# Some questions carry their choices forward from another question (e.g. C6
# "main driver" shows only the drivers ticked in C5), so they are decoded with
# that question's labels.
carried_from <- c(C6 = "C5", L18 = "C2", L20 = "L5", L21 = "L7", L22 = "L8", L23 = "L9")

decode <- function(x, tag) {
  if (tag %in% names(carried_from)) {
    own <- codebook |> filter(qid == qid_of(tag))
    if (nrow(own) == 0 || all(str_detect(own$label, "^\\$\\{"))) tag <- carried_from[[tag]]
  }
  qid <- qid_of(tag)
  cb  <- codebook |> filter(qid == !!qid)
  lab <- setNames(cb$label, cb$code)
  map_chr(x, \(v) {
    if (is.na(v)) return(NA_character_)
    codes <- str_split(v, ",")[[1]]
    out <- ifelse(codes %in% names(lab), lab[codes], paste("Code", codes))
    paste(out, collapse = "; ")
  })
}

# Paper-level questions to label (export tag in the form).
paper_tags <- c(
  E1 = "review_no_primary_data", E2 = "human_mortality", E3 = "hrp_country",
  E4 = "population_affected", E5 = "numeric_cause_specific", E6 = "deaths_2015_2025",
  E7 = "modelled_estimates", E8 = "other_ineligible",
  S5 = "publication_type", M1 = "study_design", M2 = "why_recorded",
  M4 = "death_ascertainment", M6 = "cause_source", M9 = "cause_classification",
  C1 = "geographic_scale", C2 = "country", C4 = "reporting_level",
  C5 = "crisis_drivers", C6 = "main_driver", C7 = "epidemic_type",
  L5 = "setting", L6 = "data_collected_where", L7 = "population_group",
  L8 = "age_group", L9 = "sex", L12 = "crisis_phase",
  Q1 = "appraisal_tool", Q29 = "cod_concern"
)

papers_lab <- papers
for (tag in names(paper_tags)) {
  if (tag %in% names(papers_lab)) {
    papers_lab[[paper_tags[[tag]]]] <- decode(papers_lab[[tag]], tag)
  }
}

# Eligibility: the first criterion a paper fails, in the order of the form.
# (E4, population affected, is recorded for analysis but does not exclude.)
add_eligibility <- function(df) {
  df |>
  mutate(
    exclusion_reason = case_when(
      E1 == "2" ~ "Review or commentary (set aside)",
      E1 == "3" ~ "Conference abstracts or proceedings",
      E2 == "2" ~ "Not about human mortality",
      E3 == "2" ~ "Not in an HRP country or years",
      E3 == "3" ~ "HRP country or years: can't tell",
      E5 == "2" ~ "All-cause mortality only",
      E5 == "3" ~ "Values only in figures",
      E5 == "4" ~ "Figures copied from other sources",
      E5 == "5" ~ "No mortality data",
      E5 == "6" ~ "Cause-specific data: can't tell",
      E6 == "2" ~ "No deaths in 2015-2025",
      E6 == "3" ~ "Deaths in 2015-2025: can't tell",
      E7 == "2" ~ "Modelled external estimates (set aside)",
      E8 == "2" ~ "Other reason",
      !extracted ~ "Not extracted (no reason recorded)",
      TRUE ~ NA_character_
    ),
    eligible = is.na(exclusion_reason)
  )
}
papers_lab <- add_eligibility(papers_lab)

# Papers extracted more than once: do the extractions agree?
duplicates <- readRDS(file.path(dir_processed, "duplicates.rds"))
if (nrow(duplicates) > 0) {
  duplicates |>
    add_eligibility() |>
    transmute(rec_number, extractor, extractor_type, selected,
              decision = coalesce(exclusion_reason, "Included"), n_strata) |>
    group_by(rec_number) |>
    mutate(decisions_agree = n_distinct(decision) == 1) |>
    ungroup() |>
    arrange(rec_number, desc(selected)) |>
    write_csv(file.path(dir_tables, "duplicate_extractions_agreement.csv"))
}

papers_lab <- papers_lab |>
  mutate(
    pub_year   = as_num(S7),
    period_start = as_num(L11_1),
    period_end   = as_num(L11_3),
    first_author = S3,
    # One driver per paper for colouring plots: the authors' main driver (C6),
    # or the only driver ticked in C5, or "Multiple drivers".
    driver_primary = case_when(
      !is.na(main_driver)                         ~ main_driver,
      !is.na(crisis_drivers) & !str_detect(crisis_drivers, ";") ~ crisis_drivers,
      !is.na(crisis_drivers)                      ~ "Multiple drivers",
      TRUE                                        ~ NA_character_
    ),
    title        = S4,
    n_countries  = if_else(is.na(C2), NA_integer_, str_count(C2, ",") + 1L)
  )

# ---- 2. Strata -----------------------------------------------------------------------
stratum_tags <- c(
  L18 = "country_code", L20 = "setting_code", L21 = "population_code",
  L22 = "age_code", L23 = "sex_code", L24a = "pre_hrp_code",
  L25 = "crisis_phase_code", L34 = "metrics_codes",
  V1.2 = "count_observed_code", V2.1 = "pct_of_code", V3.1 = "rate_unit_code",
  V3.3 = "rate_adjusted_code", V4.1 = "risk_denom_code",
  V4.2 = "risk_window_code", V5.1 = "ratio_type_code", V5.2 = "ratio_adjusted_code"
)
strata_lab <- strata
for (tag in names(stratum_tags)) {
  src <- stratum_tags[[tag]]
  if (src %in% names(strata_lab)) {
    strata_lab[[str_remove(src, "_codes?$")]] <- decode(strata_lab[[src]], tag)
  }
}

# Stratum period: its own years if entered, otherwise the paper's shared period.
strata_lab <- strata_lab |>
  left_join(papers_lab |> select(ResponseId, period_start, period_end,
                                 paper_country = country, paper_setting = setting,
                                 crisis_drivers, main_driver),
            by = "ResponseId") |>
  mutate(
    stratum_start = coalesce(start_year, period_start),
    stratum_end   = coalesce(end_year, period_end),
    is_baseline   = !is.na(stratum_end) & stratum_end < study_start_year
  )
# Country and setting of the stratum: its own answer (L18/L20, asked only when
# that characteristic varies across strata), otherwise the paper's shared one.
for (v in c("country", "setting")) if (!v %in% names(strata_lab)) strata_lab[[v]] <- NA_character_
strata_lab <- strata_lab |>
  mutate(stratum_country = coalesce(country, paper_country),
         stratum_setting = coalesce(setting, paper_setting)) |>
  select(-country, -setting)

# ---- 3. Cause groups ------------------------------------------------------------------
cause_lookup <- read_csv(file.path(dir_lookup, "cause_groups.csv"),
                         col_types = "iccl") |>
  arrange(order)

clean_cause <- function(x) {
  x |>
    str_remove(regex("^(cohort|immediate|other|underlying)\\s*:\\s*", ignore_case = TRUE)) |>
    str_squish() |>
    str_to_lower()
}

group_cause <- function(label) {
  cl <- clean_cause(label)
  idx <- map_int(cl, \(x) {
    if (is.na(x)) return(NA_integer_)
    hit <- which(str_detect(x, regex(cause_lookup$pattern, ignore_case = TRUE)))
    if (length(hit) == 0) NA_integer_ else hit[1]
  })
  tibble(cause_group = cause_lookup$cause_group[idx],
         vpd         = cause_lookup$vpd[idx])
}

cause_map <- values |>
  distinct(cause_label) |>
  filter(!is.na(cause_label)) |>
  bind_cols(group_cause(unique(na.omit(values$cause_label))))

# Condition shared by all strata (L10), e.g. children with SAM or people with
# sickle cell disease. Deaths in these cohorts are entered as all-cause
# mortality unless the paper gives causes, so we keep the condition (and its
# group) alongside every value to tell cohort deaths apart from attributed causes.
cohort <- papers_lab |>
  # answers such as "None: ..." or "No single disease ..." mean no shared condition
  filter(!is.na(L10), !str_detect(L10, regex("^(none|no single|no shared|n/a)\\b", ignore_case = TRUE))) |>
  transmute(ResponseId, cohort_condition = L10)
cohort <- cohort |>
  bind_cols(group_cause(cohort$cohort_condition) |> transmute(cohort_group = cause_group))

values_cat <- values |>
  left_join(cause_map, by = "cause_label") |>
  left_join(cohort, by = "ResponseId") |>
  mutate(
    is_cohort    = str_detect(cause_label, regex("^cohort:", ignore_case = TRUE)),
    is_immediate = str_detect(cause_label, regex("^immediate:", ignore_case = TRUE)),
    cause_group  = replace_na(cause_group, "Other causes")
  ) |>
  left_join(strata_lab |> select(ResponseId, stratum, stratum_label,
                                 stratum_start, stratum_end, is_baseline,
                                 stratum_country, denominator_n,
                                 any_of(c("rate_unit", "rate_name", "pct_of",
                                          "risk_denom", "risk_window",
                                          "ratio_type"))),
            by = c("ResponseId", "stratum")) |>
  left_join(papers_lab |> select(ResponseId, first_author, pub_year,
                                 crisis_drivers, main_driver, driver_primary,
                                 setting),
            by = "ResponseId")

# ---- 4. Data checks --------------------------------------------------------------------
# Things to look at by hand before trusting a figure. During the pilot these
# also point to questions in the form that may need clearer wording.
this_year <- as.integer(format(Sys.Date(), "%Y"))
checks <- bind_rows(
  strata_lab |>
    filter(!is.na(stratum_end), stratum_end > this_year) |>
    transmute(ResponseId, stratum, check = "Period ends in the future (projection?)",
              detail = paste(stratum_start, "-", stratum_end)),
  strata_lab |>
    filter(!is.na(stratum_start), stratum_start < study_start_year,
           !is.na(stratum_end), stratum_end >= study_start_year) |>
    transmute(ResponseId, stratum, check = "Period pools pre-2015 and later deaths",
              detail = paste(stratum_start, "-", stratum_end)),
  values_cat |>
    filter((!is.na(lower) & lower > value) | (!is.na(upper) & upper < value)) |>
    transmute(ResponseId, stratum, check = "Value outside its own interval",
              detail = paste0(metric, ", ", cause_label, ": ", value, " (", lower, "-", upper, ")")),
  values_cat |>
    filter(metric_code == "V2", value > 100) |>
    transmute(ResponseId, stratum, check = "Percentage above 100",
              detail = paste0(cause_label, ": ", value)),
  values_cat |>
    filter(metric_code == "V1", value != round(value)) |>
    transmute(ResponseId, stratum, check = "Death count is not a whole number",
              detail = paste0(cause_label, ": ", value))
) |>
  left_join(papers_lab |> select(ResponseId, rec_number, first_author, extractor),
            by = "ResponseId") |>
  relocate(rec_number, first_author, stratum, check, detail)
write_csv(checks, file.path(dir_tables, "data_checks.csv"))

# Cohort conditions and the group each was mapped to (review by hand too).
cohort |> count(cohort_group, cohort_condition) |>
  write_csv(file.path(dir_tables, "cohort_condition_mapping.csv"))
message(nrow(checks), " items in output/tables/data_checks.csv")

# Mapping table to review by hand (one row per cause wording).
values_cat |>
  filter(!is_all_cause) |>
  count(cause_group, cause_label, name = "n_values") |>
  arrange(cause_group, cause_label) |>
  write_csv(file.path(dir_tables, "cause_group_mapping.csv"))

message("Cause groups: ",
        paste(capture.output(print(count(distinct(values_cat, ResponseId, cause_group),
                                          cause_group, sort = TRUE), n = Inf)),
              collapse = "\n"))

saveRDS(papers_lab,  file.path(dir_processed, "papers_labelled.rds"))
saveRDS(strata_lab,  file.path(dir_processed, "strata_labelled.rds"))
saveRDS(values_cat,  file.path(dir_processed, "values_categorised.rds"))
write_csv(values_cat, file.path(dir_processed, "values_categorised.csv"))
