# =============================================================================
# 05_plots.R
# Summary figures and tables for the Chapter 1 analysis.
#
#   fig01  Eligibility: papers included and reasons for exclusion
#   fig02  Where the data come from: papers by country
#   fig03  Crisis drivers affecting the study populations
#   fig04  Where the deaths occurred (setting)
#   fig05  Study periods (each paper as a line), coloured by crisis driver
#   fig06  Mortality metrics reported
#   fig07  Scale: largest all-cause death count reported per paper
#   fig08  Causes of death reported: papers per cause group
#   fig08b Conditions that define the study cohorts (e.g. SAM, sickle cell)
#   fig09  Proportional mortality: share of deaths by cause group per paper
#   fig10  Crude mortality rates (per 10,000 per day) against the emergency threshold
#
# Figures go to output/figures/ (PNG + PDF), tables to output/tables/.
#
# Comparing across studies: deaths from different papers are NOT added up.
# Strata overlap (overall + subgroups, several periods) and papers use
# different populations, periods and reporting methods. Instead we compare:
#   - how many papers report each cause (fig08),
#   - within-paper shares of deaths (proportional mortality, fig09), which
#     are unit-free, using one headline stratum per paper,
#   - rates only where the unit is the same (fig10).
# =============================================================================

source(here::here("R", "00_setup.R"))

papers <- readRDS(file.path(dir_processed, "papers_labelled.rds"))
strata <- readRDS(file.path(dir_processed, "strata_labelled.rds"))
values <- readRDS(file.path(dir_processed, "values_categorised.rds"))

included <- papers |> filter(eligible)
n_inc <- nrow(included)

# Three colours for crisis driver; everything else is grey.
driver_levels <- c("Epidemic / pandemic", "Armed conflict", "Other or not reported")
driver_cols   <- setNames(c(pal[["blue"]], pal[["orange"]], pal[["grey"]]), driver_levels)
collapse_driver <- function(x) {
  factor(if_else(x %in% driver_levels[1:2], x, driver_levels[3]), levels = driver_levels)
}

paper_label <- function(author, year) {
  author <- str_extract(coalesce(author, "?"), "^[^,;\\s]+")
  paste0(author, " ", coalesce(as.character(year), ""))
}

# Horizontal bar chart of counts, sorted, with the count printed at the bar end.
bar_count <- function(df, var, title, subtitle = NULL, xlab = "Number of papers",
                      highlight = NULL) {
  df <- df |> count({{ var }}, name = "n") |>
    filter(!is.na({{ var }})) |>
    mutate(lab = fct_reorder({{ var }}, n),
           hl  = if (is.null(highlight)) "a" else if_else({{ var }} %in% highlight, "b", "a"))
  ggplot(df, aes(n, lab, fill = hl)) +
    geom_col(width = 0.7) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12)),
                       breaks = breaks_pretty(), labels = label_number(accuracy = 1)) +
    geom_text(aes(label = n), hjust = -0.3, size = 3.2, colour = "grey20") +
    scale_fill_manual(values = c(a = col_main, b = pal[["orange"]]), guide = "none") +
    labs(title = title, subtitle = subtitle, x = xlab, y = NULL,
         caption = review_caption()) +
    theme_review()
}

# ---- fig01: eligibility ------------------------------------------------------------
p1 <- papers |>
  mutate(outcome = coalesce(exclusion_reason, "Included: mortality data extracted")) |>
  bar_count(outcome,
            title = "Eligibility of papers sent to extraction",
            subtitle = paste0(nrow(papers), " papers; ", n_inc, " included"),
            highlight = "Included: mortality data extracted")
save_fig(p1, "fig01_eligibility", 7.5, 4.5)

# ---- fig02: countries ------------------------------------------------------------------
countries <- included |>
  select(ResponseId, country) |>
  separate_rows(country, sep = "; ") |>
  filter(!is.na(country), country != "Not reported")
p2 <- bar_count(countries, country,
                title = "Where the data come from",
                subtitle = paste0(n_inc, " included papers; a multi-country paper counts once per country"))
save_fig(p2, "fig02_countries", 7, 6)

# ---- fig03: crisis drivers ---------------------------------------------------------------
drivers <- included |>
  select(ResponseId, crisis_drivers) |>
  separate_rows(crisis_drivers, sep = "; ") |>
  filter(!is.na(crisis_drivers))
p3 <- bar_count(drivers, crisis_drivers,
                title = "Crisis drivers affecting the study populations",
                subtitle = "Papers can report more than one driver")
save_fig(p3, "fig03_crisis_drivers", 7, 4.5)

# ---- fig04: setting --------------------------------------------------------------------
p4 <- bar_count(included, setting,
                title = "Where the deaths occurred",
                subtitle = "Setting shared by all strata of a paper (blank when it varies across strata)")
save_fig(p4, "fig04_setting", 7, 4)

# ---- fig05: study periods ------------------------------------------------------------
periods <- strata |>
  semi_join(included, by = "ResponseId") |>
  group_by(ResponseId) |>
  summarise(start = suppressWarnings(min(stratum_start, na.rm = TRUE)),
            end   = suppressWarnings(max(stratum_end, na.rm = TRUE)),
            .groups = "drop") |>
  filter(is.finite(start), is.finite(end)) |>
  left_join(included |> select(ResponseId, first_author, pub_year, driver_primary),
            by = "ResponseId") |>
  mutate(driver = collapse_driver(driver_primary),
         lab    = paper_label(first_author, pub_year)) |>
  arrange(start, end) |>
  mutate(lab = fct_inorder(make.unique(lab, sep = " ")))

p5 <- ggplot(periods, aes(y = lab, colour = driver)) +
  annotate("rect", xmin = -Inf, xmax = study_start_year, ymin = -Inf, ymax = Inf,
           fill = "grey95") +
  geom_segment(aes(x = start, xend = end + 1, yend = lab), linewidth = 2,
               lineend = "round") +
  annotate("text", x = study_start_year - 0.2, y = Inf, vjust = 1.5, hjust = 1,
           label = "Baseline only\n(before 2015)", size = 2.8, colour = "grey45") +
  scale_colour_manual(values = driver_cols, drop = FALSE) +
  scale_x_continuous(breaks = seq(1980, 2030, 5)) +
  labs(title = "Study periods of included papers",
       subtitle = "Years in which the reported deaths occurred (all strata)",
       x = NULL, y = NULL, colour = NULL, caption = review_caption()) +
  theme_review(9) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 6))

save_fig(p5, "fig05_study_periods", 7.5, 9)

# ---- fig06: metrics reported --------------------------------------------------------
metrics <- values |>
  distinct(ResponseId, metric) |>
  semi_join(included, by = "ResponseId")
p6 <- bar_count(metrics, metric,
                title = "Mortality metrics reported",
                subtitle = "Papers reporting each metric for at least one stratum")
save_fig(p6, "fig06_metrics", 7, 4)

# ---- fig07: scale (deaths per paper) ----------------------------------------------------
# Largest all-cause death count for a whole stratum, excluding baselines.
deaths_paper <- values |>
  filter(metric_code == "V1", is_all_cause, is_overall, !is_baseline) |>
  group_by(ResponseId) |>
  slice_max(value, n = 1, with_ties = FALSE) |>
  ungroup() |>
  left_join(included |> select(ResponseId, country), by = "ResponseId") |>
  mutate(driver = collapse_driver(driver_primary),
         lab = paste0(paper_label(first_author, pub_year), " (",
                      str_trunc(coalesce(stratum_country, country, ""), 22), ")")) |>
  arrange(value) |>
  mutate(lab = fct_inorder(make.unique(lab, sep = " ")))

p7 <- ggplot(deaths_paper, aes(value, lab, colour = driver)) +
  geom_segment(aes(x = 1, xend = value, yend = lab), colour = "grey85", linewidth = 0.4) +
  geom_point(size = 2.5) +
  scale_x_log10(labels = label_comma(), breaks = 10^(0:6)) +
  scale_colour_manual(values = driver_cols, drop = FALSE) +
  labs(title = "Reported all-cause deaths per paper",
       subtitle = paste0("Largest whole-stratum count in each paper (log scale); ",
                         nrow(deaths_paper), " papers report an all-cause count"),
       x = "Deaths", y = NULL, colour = NULL, caption = review_caption()) +
  theme_review(9) + theme(axis.text.y = element_text(size = 6.5))
save_fig(p7, "fig07_deaths_per_paper", 7.5, 8)

# ---- fig08: cause groups reported ---------------------------------------------------
cause_papers <- values |>
  filter(!is_all_cause, !is_baseline) |>
  semi_join(included, by = "ResponseId") |>
  distinct(ResponseId, cause_group, vpd)
p8 <- cause_papers |>
  bar_count(cause_group,
            title = "Causes of death reported",
            subtitle = paste0("Papers reporting a value for each cause group (",
                              n_distinct(cause_papers$ResponseId),
                              " papers with cause-specific values)"),
            highlight = "Vaccine-preventable diseases") +
  labs(caption = review_caption(
    "Orange: vaccine-preventable diseases. Causes grouped with data/lookup/cause_groups.csv."))
save_fig(p8, "fig08_cause_groups", 7.5, 6)

# ---- fig08b: conditions defining the study cohorts -------------------------------------
# Most included papers follow a group defined by one condition (e.g. SAM,
# sickle cell disease, cancer) and report all-cause deaths within it.
cohort_papers <- values |>
  semi_join(included, by = "ResponseId") |>
  filter(!is.na(cohort_group)) |>
  distinct(ResponseId, cohort_group)
if (nrow(cohort_papers) > 0) {
  p8b <- bar_count(cohort_papers, cohort_group,
                   title = "Conditions that define the study cohorts",
                   subtitle = paste0(n_distinct(cohort_papers$ResponseId),
                                     " papers report deaths in a group defined by one condition"),
                   highlight = "Vaccine-preventable diseases") +
    labs(caption = review_caption(
      "Deaths in these cohorts are mostly all-cause, not attributed to the condition."))
  save_fig(p8b, "fig08b_cohort_conditions", 7.5, 5)
}

# ---- fig09: proportional mortality -----------------------------------------------------
# Headline stratum per paper: the non-baseline stratum with the most all-cause
# deaths. Within it, share = cause-specific deaths / all-cause deaths, summed
# by cause group. Papers that report proportional mortality directly (V2,
# "share of deaths due to each cause") are used when no counts are available.
headline <- deaths_paper |> select(ResponseId, stratum, all_cause = value)

pm_counts <- values |>
  filter(metric_code == "V1", is_overall, !is_all_cause, !is_cohort, !is_immediate) |>
  inner_join(headline, by = c("ResponseId", "stratum")) |>
  group_by(ResponseId, cause_group) |>
  summarise(share = sum(value) / first(all_cause), .groups = "drop") |>
  mutate(source = "From counts")

pm_pct <- values |>
  filter(metric_code == "V2", is_overall, !is_all_cause, !is_cohort, !is_immediate,
         !is_baseline,
         str_detect(coalesce(pct_of, ""), "proportional mortality")) |>
  anti_join(pm_counts, by = "ResponseId") |>
  group_by(ResponseId) |>
  filter(stratum == min(stratum)) |>
  group_by(ResponseId, cause_group) |>
  summarise(share = sum(value) / 100, .groups = "drop") |>
  mutate(source = "Reported as %")

pm <- bind_rows(pm_counts, pm_pct) |>
  filter(share <= 1.0001,                         # guard against entry errors
         # immediate causes (organ failure, shock) describe the mechanism, not
         # the underlying cause, so they are left out of this comparison
         cause_group != "Organ failure and shock (mechanism)") |>
  group_by(cause_group) |>
  filter(n() >= 2) |>                             # at least 2 papers per group
  ungroup() |>
  mutate(cause_group = fct_reorder(cause_group, share, .fun = median))

p9 <- ggplot(pm, aes(share, cause_group)) +
  geom_boxplot(outlier.shape = NA, width = 0.5, colour = "grey60", fill = NA) +
  geom_point(aes(colour = source), position = position_jitter(height = 0.15, seed = 1),
             size = 1.8, alpha = 0.8) +
  scale_x_continuous(labels = label_percent()) +
  coord_cartesian(xlim = c(0, 1)) +
  scale_colour_manual(values = c("From counts" = pal[["blue"]],
                                 "Reported as %" = pal[["orange"]])) +
  labs(title = "Share of deaths by cause group",
       subtitle = paste0("Proportional mortality in each paper's headline stratum; ",
                         n_distinct(pm$ResponseId), " papers, groups with at least 2 papers"),
       x = "Share of all deaths in the stratum", y = NULL, colour = NULL,
       caption = review_caption("One point per paper. Each paper's causes follow its own classification.")) +
  theme_review()
save_fig(p9, "fig09_proportional_mortality", 7.5, 6)

# ---- fig10: crude mortality rate vs emergency threshold ------------------------------------
cmr <- values |>
  filter(metric_code == "V3", is_all_cause, is_overall, !is_baseline,
         rate_unit == "Per 10,000 per day") |>
  mutate(lab = paste0(paper_label(first_author, pub_year), ": ",
                      str_trunc(stratum_label, 55)),
         driver = collapse_driver(driver_primary)) |>
  arrange(value) |>
  mutate(lab = fct_inorder(make.unique(lab, sep = " ")))

if (nrow(cmr) > 0) {
  p10 <- ggplot(cmr, aes(value, lab, colour = driver)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
    annotate("text", x = 1, y = -Inf, label = "Emergency threshold (1 per 10,000 per day)",
             hjust = 1.02, vjust = -0.6, size = 2.8, colour = "grey30") +
    { if (any(!is.na(cmr$lower)))
        geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2, na.rm = TRUE) } +
    geom_point(size = 2.5) +
    scale_colour_manual(values = driver_cols) +
    scale_y_discrete(expand = expansion(add = c(1, 0.6))) +
    labs(title = "Crude mortality rates",
         subtitle = "All-cause deaths per 10,000 people per day, whole strata",
         x = "Deaths per 10,000 per day", y = NULL, colour = NULL,
         caption = review_caption()) +
    theme_review(9)
  save_fig(p10, "fig10_crude_mortality_rate", 7.5, 4.5)
}

# ---- Tables ------------------------------------------------------------------------------
included |>
  left_join(count(strata, ResponseId, name = "n_strata_entered"), by = "ResponseId") |>
  left_join(values |> distinct(ResponseId, metric_short) |>
              group_by(ResponseId) |>
              summarise(metrics = paste(sort(metric_short), collapse = ", ")),
            by = "ResponseId") |>
  transmute(rec_number, first_author, pub_year, country, crisis_drivers,
            setting, study_design, period_start, period_end,
            n_strata = n_strata_entered, metrics, extractor_type) |>
  arrange(first_author) |>
  write_csv(file.path(dir_tables, "included_papers.csv"))

values |>
  filter(!is_all_cause, !is_baseline) |>
  group_by(cause_group) |>
  summarise(papers = n_distinct(ResponseId), strata = n_distinct(ResponseId, stratum),
            values = n(), example_wording = paste(head(unique(cause_label), 4), collapse = " | ")) |>
  arrange(desc(papers)) |>
  write_csv(file.path(dir_tables, "cause_groups_summary.csv"))

message("Figures written to ", dir_figures)
