
library(tidyverse)
library(here)
source(here("scripts", "feature_sets.R"))

clean <- readRDS(here("data", "clean", "patients_clean.rds"))
folds <- read_csv(here("data", "clean", "cv_folds.csv"), show_col_types = FALSE)
dat   <- clean |> left_join(folds, by = "patient_id", suffix = c("", ".f"))

dat$died <- as.numeric(as.character(dat$deceased))

dir.create(here("eda", "figures"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("eda", "tables"),  showWarnings = FALSE, recursive = TRUE)

theme_set(theme_minimal(base_size = 13))
save_fig <- function(p, name, w = 6, h = 4.5) {
  ggsave(here("eda", "figures", paste0(name, ".png")), p,
         width = w, height = h, dpi = 300, bg = "white")
}
nice_name <- function(x) str_to_title(str_replace_all(x, "_", " "))

# Quick look
glimpse(dat)
cat("\nBaseline vars:", baseline_vars, "\nResponse vars:", response_vars, "\n")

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

tbl_num <- function(v) {
  dat |> group_by(outcome) |>
    summarise(value = sprintf("%.1f [%.1f, %.1f]",
                              median(.data[[v]], na.rm = TRUE),
                              quantile(.data[[v]], .25, na.rm = TRUE),
                              quantile(.data[[v]], .75, na.rm = TRUE)),
              .groups = "drop") |>
    mutate(variable = v, level = "median [IQR]")
}
tbl_cat <- function(v) {
  dat |>
    mutate(level = replace_na(as.character(.data[[v]]), "(missing)")) |>
    count(outcome, level) |>
    group_by(outcome) |>
    mutate(value = sprintf("%d (%.1f%%)", n, 100 * n / sum(n))) |>
    ungroup() |>
    transmute(outcome, variable = v, level, value)
}
all_vars <- c(baseline_vars, response_vars)
table1 <- map_dfr(all_vars, \(v) if (is.numeric(dat[[v]])) tbl_num(v) else tbl_cat(v)) |>
  pivot_wider(names_from = outcome, values_from = value) |>
  mutate(set = if_else(variable %in% baseline_vars, "Baseline", "Early response"),
         .before = 1)
write_csv(table1, here("eda", "tables", "table1_by_outcome.csv"))

miss <- map_dfr(all_vars, \(v) {
  x <- dat[[v]]
  tibble(variable = v,
         pct_NA = 100 * mean(is.na(x)),
         pct_Unknown = 100 * mean(!is.na(x) &
                                    str_detect(as.character(x), regex("unknown", TRUE))))
})
write_csv(miss, here("eda", "tables", "missingness.csv"))

p <- miss |>
  pivot_longer(starts_with("pct_"), names_to = "type", values_to = "pct") |>
  mutate(type = recode(type, pct_NA = "Missing (NA)", pct_Unknown = "Explicit 'Unknown'")) |>
  ggplot(aes(pct, reorder(nice_name(variable), pct), fill = type)) +
  geom_col() +
  labs(x = "% of children", y = NULL, fill = NULL,
       title = "Missing and 'Unknown' values by variable") +
  theme(legend.position = "bottom")
save_fig(p, "02_missingness", 7, 5)

skewed <- function(v) str_detect(v, regex("wbc|mrd|blast", TRUE))

plot_numeric <- function(v) {
  p <- ggplot(dat, aes(outcome, .data[[v]], fill = outcome)) +
    geom_violin(alpha = .35, show.legend = FALSE, na.rm = TRUE) +
    geom_boxplot(width = .2, outlier.shape = NA, show.legend = FALSE, na.rm = TRUE) +
    labs(x = NULL, y = nice_name(v), title = paste(nice_name(v), "by survival status"))
  if (skewed(v)) p <- p + scale_y_continuous(trans = "pseudo_log") +
      labs(y = paste0(nice_name(v), " (pseudo-log scale)"))
  p
}
plot_categorical <- function(v) {
  d <- dat |>
    mutate(level = replace_na(as.character(.data[[v]]), "(missing)")) |>
    group_by(level) |>
    summarise(n = n(), mortality = 100 * mean(died, na.rm = TRUE), .groups = "drop")
  ggplot(d, aes(reorder(level, mortality), mortality)) +
    geom_col(fill = "#c0504d", width = .65) +
    geom_text(aes(label = paste0(round(mortality, 1), "%\n(n=", n, ")")), vjust = -0.2, size = 3.3) +
    scale_y_continuous(expand = expansion(mult = c(0, .25))) +
    labs(x = nice_name(v), y = "Mortality (%)",
         title = paste("Mortality by", tolower(nice_name(v)))) +
    theme(axis.text.x = element_text(angle = 25, hjust = 1))
}

for (v in all_vars) {
  p <- if (is.numeric(dat[[v]])) plot_numeric(v) else plot_categorical(v)
  prefix <- if (v %in% baseline_vars) "baseline" else "response"
  save_fig(p, paste0("03_", prefix, "_", v))
}

# Histograms of continuous features
for (v in all_vars[map_lgl(all_vars, \(v) is.numeric(dat[[v]]))]) {
  p <- ggplot(dat, aes(.data[[v]])) +
    geom_histogram(bins = 40, fill = "grey40", na.rm = TRUE) +
    labs(x = nice_name(v), y = "Count", title = paste("Distribution of", tolower(nice_name(v))))
  if (skewed(v)) p <- p + scale_x_continuous(trans = "pseudo_log")
  save_fig(p, paste0("04_hist_", v))
}

num_resp <- response_vars[map_lgl(response_vars, \(v) is.numeric(dat[[v]]))]
cor_mat <- cor(dat[num_resp], use = "pairwise.complete.obs", method = "spearman")
write_csv(as_tibble(cor_mat, rownames = "variable"),
          here("eda", "tables", "response_spearman.csv"))

p <- as_tibble(cor_mat, rownames = "a") |>
  pivot_longer(-a, names_to = "b", values_to = "rho") |>
  ggplot(aes(nice_name(a), nice_name(b), fill = rho)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", rho))) +
  scale_fill_gradient2(limits = c(-1, 1), low = "#2166ac", mid = "white", high = "#b2182b") +
  labs(x = NULL, y = NULL, fill = "Spearman",
       title = "Correlation among early-response measures")
save_fig(p, "05_response_correlation", 6, 5)


surv_d <- dat |> filter(!is.na(os_days))   # 6 children have no os_days
p <- ggplot(surv_d, aes(os_days / 365.25, fill = outcome)) +
  geom_histogram(bins = 40, position = "identity", alpha = .6) +
  labs(x = "Years from diagnosis to death / last contact", y = "Count",
       fill = NULL, title = "Follow-up time by survival status") +
  theme(legend.position = "bottom")
save_fig(p, "06_followup_time")

fold_tab <- dat |> group_by(fold) |>
  summarise(n = n(), deaths = sum(died, na.rm = TRUE),
            mortality_pct = round(100 * mean(died, na.rm = TRUE), 1))
write_csv(fold_tab, here("eda", "tables", "fold_balance.csv"))
print(fold_tab)

cc_tab <- dat |> group_by(complete_case) |>
  summarise(n = n(), mortality_pct = round(100 * mean(died, na.rm = TRUE), 1))
write_csv(cc_tab, here("eda", "tables", "complete_case_vs_excluded.csv"))
print(cc_tab)

race_var <- baseline_vars[str_detect(baseline_vars, regex("race", TRUE))][1]
if (!is.na(race_var)) {
  print(plot_categorical(race_var)$data)
}

tab <- table(dat$complete_case, dat$died)
print(tab)
print(fisher.test(tab))

message("EDA done. Figures in eda/figures, tables in eda/tables.")