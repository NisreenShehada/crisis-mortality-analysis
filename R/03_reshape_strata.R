# =============================================================================
# 03_reshape_strata.R
# Reshape the strata loop and the value tables into long ("tidy") tables.
#
# In the export every stratum (up to 15 per paper) has its own set of columns,
# and every value table is a 41-row x 3-column grid (all-cause + 40 causes;
# value, lower, upper), repeated for each metric and each breakdown category.
# Here we turn that into:
#
#   strata.rds  one row per paper x stratum (label, denominator, period, ...)
#   causes.rds  one row per paper x cause, in the paper's own wording (M10)
#   values.rds  one row per paper x stratum x metric x category x cause,
#               with value, lower and upper bound      <- main analysis table
# =============================================================================

source(here::here("R", "00_setup.R"))

papers   <- readRDS(file.path(dir_processed, "papers.rds"))
col_dict <- readRDS(file.path(dir_processed, "column_dictionary.rds"))

# Which extractions go forward. Use "responses.rds" instead to keep every
# extraction (e.g. for extractor agreement).
dat <- papers |> filter(extracted)

# ---- 1. Causes listed once per paper (M10_1 ... M10_40) -----------------------------
causes <- dat |>
  select(ResponseId, rec_number, matches("^M10_\\d+$")) |>
  pivot_longer(-c(ResponseId, rec_number), names_to = "col",
               values_to = "cause_label", values_drop_na = TRUE) |>
  mutate(cause_code = as.integer(str_remove(col, "M10_"))) |>
  select(-col)

# ---- 2. Stratum-level fields -------------------------------------------------------
stratum_cols <- col_dict |>
  filter(!is.na(stratum), !is_value, col %in% names(dat)) |>
  pull(col)

strata <- dat |>
  select(ResponseId, rec_number, all_of(stratum_cols)) |>
  pivot_longer(-c(ResponseId, rec_number), names_to = "col",
               values_drop_na = TRUE) |>
  mutate(stratum = as.integer(str_extract(col, "^\\d+")),
         field   = str_remove(col, "^\\d+_")) |>
  select(-col) |>
  pivot_wider(names_from = field, values_from = value) |>
  filter(!is.na(L14))                       # a stratum exists once it has a label

# Friendlier names for the fields used downstream (codes stay as in the form).
strata <- strata |>
  rename(any_of(c(
    stratum_label     = "L14",
    denominator_n     = "L15_1",
    denominator_who   = "L15_2",
    breakdown_by      = "L16",
    country_code      = "L18",
    area              = "L19",
    setting_code      = "L20",
    population_code   = "L21",
    age_code          = "L22",
    age_text          = "L22_10_TEXT",
    sex_code          = "L23",
    start_year        = "L24_1",
    start_month       = "L24_2",
    end_year          = "L24_3",
    end_month         = "L24_4",
    pre_hrp_code      = "L24a",
    crisis_phase_code = "L25",
    intervention      = "L26",
    data_source       = "L27",
    clinical_subgroup = "L29",
    ethnic_group      = "L30",
    time_since_onset  = "L32a",
    care_programme    = "L32b",
    other_char_value  = "L33",
    metrics_codes     = "L34",
    causes_codes      = "L35",
    stratum_notes     = "L36",
    # metric-specific details
    count_observed_code = "V1.2",
    pct_of_code         = "V2.1",
    pct_group           = "V2.2",
    rate_unit_code      = "V3.1",
    rate_unit_text      = "V3.1_6_TEXT",
    rate_name           = "V3.2",
    rate_adjusted_code  = "V3.3",
    risk_denom_code     = "V4.1",
    risk_window_code    = "V4.2",
    risk_window_text    = "V4.2_3_TEXT",
    ratio_type_code     = "V5.1",
    ratio_adjusted_code = "V5.2",
    ratio_reference     = "V5.3_1"
  ))) |>
  mutate(across(any_of(c("denominator_n", "start_year", "start_month",
                         "end_year", "end_month")), as_num))

# Breakdown category labels (L17_1 ... L17_6) in long form.
categories <- strata |>
  select(ResponseId, stratum, matches("^L17_\\d+$")) |>
  pivot_longer(matches("^L17_\\d+$"), names_to = "col",
               values_to = "category_label", values_drop_na = TRUE) |>
  mutate(category = as.integer(str_remove(col, "L17_"))) |>
  select(-col)

# ---- 3. Value tables ------------------------------------------------------------
value_cols <- col_dict |> filter(is_value, col %in% names(dat))

values <- dat |>
  select(ResponseId, rec_number, all_of(value_cols$col)) |>
  pivot_longer(-c(ResponseId, rec_number), names_to = "col",
               values_drop_na = TRUE) |>
  left_join(value_cols |> select(col, stratum, metric_code, category,
                                 cause_code, value_part), by = "col") |>
  mutate(value = as_num(value)) |>
  select(-col) |>
  pivot_wider(names_from = value_part, values_from = value) |>
  # Some cells have only a bound filled; keep rows that have a value.
  filter(!is.na(value)) |>
  mutate(category = replace_na(category, 0L)) |>
  left_join(metric_lookup, by = "metric_code") |>
  # Cause labels: x41 is all-cause, x1..x40 come from M10.
  left_join(causes |> select(ResponseId, cause_code, cause_label),
            by = c("ResponseId", "cause_code")) |>
  mutate(
    is_all_cause = cause_code == 41,
    cause_label  = if_else(is_all_cause, "All-cause mortality", cause_label)
  ) |>
  left_join(categories, by = c("ResponseId", "stratum", "category")) |>
  mutate(
    category_label = case_when(
      category == 0 ~ "(no breakdown)",
      TRUE          ~ category_label
    ),
    # The value for the stratum as a whole: no breakdown, or the 'Overall' row.
    is_overall = category == 0 |
      str_detect(coalesce(category_label, ""), regex("^overall$", ignore_case = TRUE))
  ) |>
  relocate(ResponseId, rec_number, stratum, metric_code, metric, category,
           category_label, is_overall, cause_code, cause_label, is_all_cause,
           value, any_of(c("lower", "upper")))

# Checks: every value should have a cause label and a stratum.
n_no_label <- sum(is.na(values$cause_label))
if (n_no_label > 0) warning(n_no_label, " values have no cause label (check M10).")
n_no_stratum <- anti_join(values, strata, by = c("ResponseId", "stratum")) |> nrow()
if (n_no_stratum > 0) warning(n_no_stratum, " values belong to a stratum with no label.")

message(nrow(strata), " strata in ", n_distinct(strata$ResponseId), " papers; ",
        nrow(values), " values (", sum(values$is_overall), " for whole strata).")
print(count(values, metric), n = Inf)

saveRDS(causes, file.path(dir_processed, "causes.rds"))
saveRDS(strata, file.path(dir_processed, "strata.rds"))
saveRDS(values, file.path(dir_processed, "values.rds"))
write_csv(values, file.path(dir_processed, "values_long.csv"))
