library(tidyverse)
library(here)
library(survival)
source(here("scripts", "feature_sets.R"))
source(here("scripts", "save_predictions.R"))

clean <- readRDS(here("data", "clean", "patients_clean.rds"))
folds <- read_csv(here("data", "clean", "cv_folds.csv"), show_col_types = FALSE)
model_data <- clean |> left_join(folds, by = "patient_id")

# Checks
nrow(model_data)                       # expect 1541
sum(is.na(model_data$os_days))         # expect 6
baseline_vars                          # see the column names

# Drop the 6 children with no os_days
surv_data <- model_data |> filter(!is.na(os_days))

# Make MRD groups so we can draw curves
surv_data <- surv_data |>
  mutate(mrd_group = ifelse(mrd_day29 < 0.01, "MRD < 0.01%", "MRD >= 0.01%"))

# Check the group sizes (expect about 1052 and 472)
table(surv_data$mrd_group, useNA = "ifany")

# Kaplan-Meier curves by MRD group
km_mrd <- survfit(Surv(os_days, deceased) ~ mrd_group, data = surv_data)

plot(km_mrd, col = c("red", "blue"), lwd = 2,
     xlab = "Days since diagnosis", ylab = "Survival probability",
     main = "Survival by Day 29 MRD")
legend("bottomleft", legend = c("MRD < 0.01%", "MRD >= 0.01%"),
       col = c("red", "blue"), lwd = 2)

# Log-rank test: do the curves differ more than chance?
survdiff(Surv(os_days, deceased) ~ mrd_group, data = surv_data)

#Survival Summary
summary(km_mrd, times = 1825)

km_cell <- survfit(Surv(os_days, deceased) ~ cell_origin, data = surv_data)
summary(km_cell, times = 1825)
survdiff(Surv(os_days, deceased) ~ cell_origin, data = surv_data)

# Viz
# 1. Four MRD levels
surv_data <- surv_data |>
  mutate(mrd_level = cut(mrd_day29,
                         breaks = c(-Inf, 0.01, 0.1, 1, Inf),
                         labels = c("< 0.01%", "0.01 to < 0.1%",
                                    "0.1 to < 1%", ">= 1%"),
                         right = FALSE))

table(surv_data$mrd_level, useNA = "ifany")   # expect 1052, 181, 165, 126

# 2. Fit Kaplan-Meier and log-rank test
km4 <- survfit(Surv(os_days, deceased) ~ mrd_level, data = surv_data)
sd4 <- survdiff(Surv(os_days, deceased) ~ mrd_level, data = surv_data)
pchisq(sd4$chisq, df = length(sd4$n) - 1, lower.tail = FALSE)  # should be tiny

# 3. Turn the curves into a data frame for ggplot
lvls <- levels(surv_data$mrd_level)
km_df <- tibble(
  time  = km4$time / 365.25,
  surv  = km4$surv,
  group = rep(sub("mrd_level=", "", names(km4$strata)), km4$strata)
)
km_df <- bind_rows(tibble(time = 0, surv = 1, group = lvls), km_df)

# 5-year survival for the labels
s5 <- summary(km4, times = 1825)
lab_df <- tibble(group = sub("mrd_level=", "", as.character(s5$strata)),
                 surv  = s5$surv)

# Legend text with group sizes
n_tbl <- table(surv_data$mrd_level)
leg_text <- c("Very low: under 0.01%",
              "Low: 0.01% to under 0.1%",
              "Moderate: 0.1% to under 1%",
              "High: 1% or more")
leg  <- paste0(leg_text, " (n = ", prettyNum(as.integer(n_tbl), big.mark = ","), ")")
cols <- c("#2166AC", "#67A9CF", "#EF8A62", "#B2182B")
names(cols) <- lvls

# 4. The figure
km_plot <- ggplot(km_df, aes(x = time, y = surv, color = group)) +
  geom_step(linewidth = 1) +
  geom_vline(xintercept = 5, linetype = "dashed", color = "gray60") +
  geom_text(data = lab_df,
            aes(x = 5.15, y = surv + 0.025,
                label = paste0(round(100 * surv, 1), "%"),
                color = group),
            hjust = 0, show.legend = FALSE, inherit.aes = FALSE) +
  annotate("text", x = 0.2, y = 0.45, hjust = 0,
           label = "Groups differ significantly\n(log-rank p < 0.001)") +
  scale_color_manual(values = cols, breaks = lvls, labels = leg) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.4, 1)) +
  labs(x = "Years since diagnosis",
       y = "Share of children still alive",
       color = "Leukemia cells left after\n1 month of treatment (MRD)",
       title = "Children with more leukemia left after one month had lower survival",
       subtitle = "Each line is a group of children. A higher line means more of them are still alive.",
       caption = "Dashed line marks 5 years; percentages show survival at 5 years. Y-axis begins at 40%.") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 2, title.position = "top"))

km_plot
ggsave(here("survival", "km_mrd_levels.png"), km_plot,
       width = 8, height = 6, dpi = 200)
