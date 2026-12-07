library(tidyverse)
library(here)
source(here("scripts", "feature_sets.R"))

clean <- readRDS(here("data", "clean", "patients_clean.rds"))
folds <- read_csv(here("data", "clean", "cv_folds.csv"), show_col_types = FALSE)
dat   <- clean |> left_join(folds, by = "patient_id", suffix = c("", ".f"))

# numeric 0/1 death indicator (1 = died), regardless of how it is stored
dat$died <- as.numeric(as.character(dat$deceased))

dir.create(here("eda", "figures"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("eda", "tables"),  showWarnings = FALSE, recursive = TRUE)

theme_set(theme_minimal(base_size = 13))
save_fig <- function(p, name, w = 6, h = 4.5) {
  ggsave(here("eda", "figures", paste0(name, ".png")), p,
         width = w, height = h, dpi = 300, bg = "white")
}

# Readable labels for a non-medical audience
label_map <- c(
  age          = "Age at diagnosis (years)",
  sex          = "Sex",
  race         = "Race",
  ethnicity    = "Ethnicity",
  wbc          = "White blood cell count at diagnosis",
  cell_origin  = "Leukemia cell type (B vs T)",
  cns_status   = "CNS involvement at diagnosis",
  bcr_abl1     = "BCR-ABL1 status",
  blasts_day8  = "Bone marrow blasts, day 8 (%)",
  blasts_day29 = "Bone marrow blasts, day 29 (%)",
  mrd_day29    = "MRD, day 29 (%)"
)
nice_name <- function(x) str_to_title(str_replace_all(x, "_", " "))
lab <- function(v) {
  out <- unname(label_map[v])
  ifelse(is.na(out), nice_name(v), out)
}

# Quick look
glimpse(dat)
cat("\nBaseline vars:", baseline_vars, "\nResponse vars:", response_vars, "\n")

all_vars <- c(baseline_vars, response_vars)

out_tab <- dat |> count(outcome) |> mutate(pct = round(100 * n / sum(n), 1))
write_csv(out_tab, here("eda", "tables", "outcome_distribution.csv"))
print(out_tab)

p <- ggplot(out_tab, aes(outcome, n, fill = outcome)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")), vjust = -0.4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Number of children",
       title = "Survival status at last contact")
save_fig(p, "01_outcome_distribution", 5, 4)

# table baseline
tbl_num <- function(v) {
  base <- dat |> group_by(outcome) |>
    summarise(
      `median [IQR]` = sprintf("%.1f [%.1f, %.1f]",
                               median(.data[[v]], na.rm = TRUE),
                               quantile(.data[[v]], .25, na.rm = TRUE),
                               quantile(.data[[v]], .75, na.rm = TRUE)),
      `n missing` = sprintf("%d (%.1f%%)", sum(is.na(.data[[v]])),
                            100 * mean(is.na(.data[[v]]))),
      `n (%) with value > 0` = sprintf("%d (%.1f%%)",
                                       sum(.data[[v]] > 0, na.rm = TRUE),
                                       100 * sum(.data[[v]] > 0, na.rm = TRUE) /
                                         sum(!is.na(.data[[v]]))),
      .groups = "drop")
  if (!v %in% response_vars) base <- select(base, -`n (%) with value > 0`)
  base |>
    pivot_longer(-outcome, names_to = "level", values_to = "value") |>
    mutate(variable = v)
}
tbl_cat <- function(v) {
  dat |>
    mutate(level = replace_na(as.character(.data[[v]]), "(missing)")) |>
    count(outcome, level) |>
    complete(outcome, level, fill = list(n = 0L)) |>   # show 0 (0.0%) not NA
    group_by(outcome) |>
    mutate(value = sprintf("%d (%.1f%%)", n, 100 * n / sum(n))) |>
    ungroup() |>
    transmute(outcome, variable = v, level, value)
}
table1 <- map_dfr(all_vars, \(v) if (is.numeric(dat[[v]])) tbl_num(v) else tbl_cat(v)) |>
  pivot_wider(names_from = outcome, values_from = value) |>
  mutate(label = lab(variable),
         set = if_else(variable %in% baseline_vars, "Baseline", "Early response"),
         .before = 1)
write_csv(table1, here("eda", "tables", "table1_by_outcome.csv"))

# missness
miss <- map_dfr(all_vars, \(v) {
  x <- dat[[v]]
  tibble(variable = v,
         pct_NA = round(100 * mean(is.na(x)), 1),
         pct_Unknown = round(100 * mean(!is.na(x) &
                                          str_detect(as.character(x), regex("unknown", TRUE))), 1))
})
write_csv(miss, here("eda", "tables", "missingness.csv"))

p <- miss |>
  pivot_longer(starts_with("pct_"), names_to = "type", values_to = "pct") |>
  mutate(type = recode(type, pct_NA = "Missing (NA)", pct_Unknown = "Explicit 'Unknown'")) |>
  ggplot(aes(pct, reorder(lab(variable), pct, FUN = sum), fill = type)) +
  geom_col() +
  labs(x = "% of children", y = NULL, fill = NULL,
       title = "Missing and 'Unknown' values by variable") +
  theme(legend.position = "bottom")
save_fig(p, "02_missingness", 8, 5)

#Early-response variables (many children have exactly 0):
#    (a) % of children with value > 0, by survival status
#    (b) distribution among children with value > 0 (log scale)

detect_tab <- map_dfr(response_vars, \(v) {
  dat |> filter(!is.na(.data[[v]])) |> group_by(outcome) |>
    summarise(variable = v, n = n(), n_pos = sum(.data[[v]] > 0),
              pct_pos = round(100 * n_pos / n, 1), .groups = "drop")
})
detect_p <- map_dfr(response_vars, \(v) {
  d <- dat |> filter(!is.na(.data[[v]]))
  tibble(variable = v, p_fisher = fisher.test(table(d[[v]] > 0, d$died))$p.value)
})
detect_out <- left_join(detect_tab, detect_p, by = "variable") |>
  mutate(p_fisher = signif(p_fisher, 3))
write_csv(detect_out, here("eda", "tables", "response_detectable_by_outcome.csv"))
print(detect_out)

plot_detectable <- function(v) {
  d <- filter(detect_tab, variable == v)
  ggplot(d, aes(outcome, pct_pos, fill = outcome)) +
    geom_col(width = .6, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.1f%%\n(%d/%d)", pct_pos, n_pos, n)), vjust = -0.2) +
    scale_y_continuous(expand = expansion(mult = c(0, .3))) +
    labs(x = NULL, y = "% of children with value > 0",
         title = lab(v),
         subtitle = "Share of children with a value above 0, by survival status")
}
plot_nonzero <- function(v) {
  d <- dat |> filter(.data[[v]] > 0)
  n_zero <- sum(dat[[v]] == 0, na.rm = TRUE)
  ggplot(d, aes(outcome, .data[[v]], fill = outcome)) +
    geom_boxplot(alpha = .4, outlier.shape = NA, show.legend = FALSE) +
    geom_jitter(width = .15, alpha = .25, size = .8, show.legend = FALSE) +
    scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
    labs(x = NULL, y = paste0(lab(v), " (log scale)"),
         title = paste0(lab(v), ": children with value > 0"),
         caption = paste0(n_zero, " children with value = 0 are not shown."))
}

# One figure per remaining feature
plot_numeric <- function(v) {
  p <- ggplot(dat, aes(outcome, .data[[v]], fill = outcome)) +
    geom_violin(alpha = .35, show.legend = FALSE, na.rm = TRUE) +
    geom_boxplot(width = .2, outlier.shape = NA, show.legend = FALSE, na.rm = TRUE) +
    labs(x = NULL, y = lab(v), title = paste(lab(v), "by survival status"))
  if (v == "wbc") p <- p + scale_y_continuous(trans = "pseudo_log") +
      labs(y = paste0(lab(v), " (pseudo-log scale)"))
  p
}
plot_categorical <- function(v, min_n = 20) {
  d <- dat |>
    mutate(level = replace_na(as.character(.data[[v]]), "(missing)")) |>
    group_by(level) |>
    summarise(n = n(), deaths = sum(died, na.rm = TRUE),
              mortality = 100 * mean(died, na.rm = TRUE), .groups = "drop")
  small <- d$level[d$n < min_n]
  cap <- if (length(small) > 0)
    paste0("Group(s) with fewer than ", min_n, " children (",
           paste(small, collapse = ", "),
           ") are too small to interpret reliably.") else NULL
  ggplot(d, aes(reorder(level, mortality), mortality)) +
    geom_col(fill = "#c0504d", width = .65) +
    geom_text(aes(label = paste0(round(mortality, 1), "%\n(", deaths, "/", n, ")")),
              vjust = -0.2, size = 3.3) +
    scale_y_continuous(expand = expansion(mult = c(0, .3))) +
    labs(x = lab(v), y = "Mortality (%)",
         title = paste0("Mortality by ", lab(v)), caption = cap) +
    theme(axis.text.x = element_text(angle = 25, hjust = 1))
}

for (v in baseline_vars) {
  p <- if (is.numeric(dat[[v]])) plot_numeric(v) else plot_categorical(v)
  save_fig(p, paste0("03_baseline_", v))
}
for (v in response_vars) {
  save_fig(plot_detectable(v), paste0("03_response_", v, "_detectable"))
  save_fig(plot_nonzero(v),    paste0("03_response_", v, "_nonzero"))
}

# Histograms of continuous features
for (v in all_vars[map_lgl(all_vars, \(v) is.numeric(dat[[v]]))]) {
  p <- ggplot(dat, aes(.data[[v]])) +
    geom_histogram(bins = 40, fill = "grey40", na.rm = TRUE) +
    labs(x = lab(v), y = "Count", title = paste("Distribution of", lab(v)))
  if (v == "wbc" || v %in% response_vars) p <- p + scale_x_continuous(trans = "pseudo_log")
  save_fig(p, paste0("04_hist_", v))
}

# correlation 

num_resp <- response_vars[map_lgl(response_vars, \(v) is.numeric(dat[[v]]))]
cor_mat <- cor(dat[num_resp], use = "pairwise.complete.obs", method = "spearman")
write_csv(as_tibble(round(cor_mat, 2), rownames = "variable"),
          here("eda", "tables", "response_spearman.csv"))

p <- as_tibble(cor_mat, rownames = "a") |>
  pivot_longer(-a, names_to = "b", values_to = "rho") |>
  ggplot(aes(lab(a), lab(b), fill = rho)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", rho))) +
  scale_fill_gradient2(limits = c(-1, 1), low = "#2166ac", mid = "white", high = "#b2182b") +
  labs(x = NULL, y = NULL, fill = "Spearman",
       title = "Correlation among early-response measures") +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
save_fig(p, "05_response_correlation", 7, 5)

# survival mode

surv_d <- dat |> filter(!is.na(os_days))   # 6 children have no os_days
p <- ggplot(surv_d, aes(os_days / 365.25, fill = outcome)) +
  geom_histogram(bins = 40, position = "identity", alpha = .6) +
  labs(x = "Years from diagnosis to death / last contact", y = "Count",
       fill = NULL, title = "Follow-up time by survival status") +
  theme(legend.position = "bottom")
save_fig(p, "06_followup_time")

# sanity check
fold_tab <- dat |> group_by(fold) |>
  summarise(n = n(), deaths = sum(died, na.rm = TRUE),
            mortality_pct = round(100 * mean(died, na.rm = TRUE), 1))
write_csv(fold_tab, here("eda", "tables", "fold_balance.csv"))
print(fold_tab)

cc_tab <- dat |> group_by(complete_case) |>
  summarise(n = n(), mortality_pct = round(100 * mean(died, na.rm = TRUE), 1))
write_csv(cc_tab, here("eda", "tables", "complete_case_vs_excluded.csv"))
print(cc_tab)

# (d) Are children with missing predictors more likely to die? ? ?
tab <- table(dat$complete_case, dat$died)
print(tab)
print(fisher.test(tab))

message("EDA done. Figures in eda/figures, tables in eda/tables.")