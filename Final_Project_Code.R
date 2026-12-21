# Final_Project_Code.R
# STAT 184 Final Project: College Degrees and Household Income Across U.S. States
# Ryan Broadhurst, Student ID: 963000483
#
# This is the complete R code from Final_Project_Report.qmd, in the same order.
# Run it from the project folder (the folder that contains data/raw/).
# Inputs:  data/raw/acs2025_education_by_state.json
#          data/raw/acs2025_income_by_state.json
# Outputs: data/acs2025_education_clean.csv, data/acs2025_income_clean.csv,
#          and the tables and model summary in results/
# Packages: dplyr, ggplot2, jsonlite, knitr
# install.packages(c("dplyr", "ggplot2", "jsonlite", "knitr"))  # once, if needed

# ---- setup ----
library(dplyr)
library(ggplot2)
library(jsonlite)

theme_set(theme_minimal(base_size = 10))
dir.create("results", showWarnings = FALSE)

# Format a number with a fixed number of decimals for the report text
fmt <- function(x, digits = 1) formatC(x, digits = digits, format = "f")

# ---- import ----
# Each raw file is a JSON array of arrays from the Census API.
# fromJSON() turns it into a character matrix; row 1 holds the column names.
edu_json <- fromJSON("data/raw/acs2025_education_by_state.json")
inc_json <- fromJSON("data/raw/acs2025_income_by_state.json")

edu_raw <- as.data.frame(edu_json[-1, ])
names(edu_raw) <- edu_json[1, ]
inc_raw <- as.data.frame(inc_json[-1, ])
names(inc_raw) <- inc_json[1, ]

# Inspect the imported tables: dimensions and column types
edu_dim <- dim(edu_raw)
inc_dim <- dim(inc_raw)
edu_types <- vapply(edu_raw, class, character(1))
inc_types <- vapply(inc_raw, class, character(1))
stopifnot(edu_dim[2] == 4, inc_dim[2] == 4,
          all(edu_types == "character"), all(inc_types == "character"))

# ---- prepare ----
# Keep the columns needed for the question and give them clear names.
# The Census API stores every value as text, so the estimates are converted
# to numbers. The FIPS code stays as text so leading zeros ("01") are kept.
education <- edu_raw |>
  transmute(state_fips = state,
            state_name = NAME,
            bach_pct = as.numeric(S1501_C02_015E),
            bach_moe = as.numeric(S1501_C02_015M))

income <- inc_raw |>
  transmute(state_fips = state,
            income_name = NAME,
            median_income = as.numeric(B19013_001E),
            income_moe = as.numeric(B19013_001M))

# Checks before cleaning: missing values, repeated keys, and Census
# annotation codes (large negative numbers such as -666666666).
edu_missing <- sum(!complete.cases(education))
inc_missing <- sum(!complete.cases(income))
edu_dup_keys <- education |> count(state_fips) |> filter(n > 1)
inc_dup_keys <- income |> count(state_fips) |> filter(n > 1)
edu_bad_codes <- sum(education$bach_pct < 0 | education$bach_moe < 0)
inc_bad_codes <- sum(income$median_income < 0 | income$income_moe < 0)

stopifnot(edu_missing == 0, inc_missing == 0,
          nrow(edu_dup_keys) == 0, nrow(inc_dup_keys) == 0,
          edu_bad_codes == 0, inc_bad_codes == 0,
          all(education$bach_pct >= 0 & education$bach_pct <= 100),
          all(income$median_income > 0))

# ---- clean ----
# The question is about the 50 states. The files also contain the
# District of Columbia (FIPS 11) and Puerto Rico (FIPS 72), which are removed.
non_states <- c("11", "72")

exclusions <- education |>
  filter(state_fips %in% non_states) |>
  select(state_fips, state_name) |>
  mutate(reason = case_when(
    state_fips == "11" ~ "Federal district, not a state",
    state_fips == "72" ~ "U.S. territory, not a state"
  ))

education_states <- education |> filter(!state_fips %in% non_states)
income_states <- income |> filter(!state_fips %in% non_states)

stopifnot(nrow(exclusions) == 2,
          nrow(education_states) == 50, nrow(income_states) == 50)

# Keys that appear in one table but not the other
unmatched_edu <- anti_join(education_states, income_states,
                           by = join_by(state_fips))
unmatched_inc <- anti_join(income_states, education_states,
                           by = join_by(state_fips))
stopifnot(nrow(unmatched_edu) == 0, nrow(unmatched_inc) == 0)

# ---- join ----
states <- education_states |>
  left_join(income_states, by = join_by(state_fips),
            relationship = "one-to-one")

# ---- after-join ----
# The state names from the two files should agree for every matched key.
stopifnot(nrow(states) == 50,
          all(states$state_name == states$income_name))

# ---- tbl-audit ----
audit <- data.frame(
  Check = c("Records imported, education / income",
            "Rows with missing values, education / income",
            "Repeated state keys, education / income",
            "Census annotation codes (negative values)",
            "Records removed (D.C. and Puerto Rico)",
            "Unmatched state keys, education / income",
            "States after the join / with matching names"),
  Result = c(paste(nrow(education), "/", nrow(income)),
             paste(edu_missing, "/", inc_missing),
             paste(nrow(edu_dup_keys), "/", nrow(inc_dup_keys)),
             edu_bad_codes + inc_bad_codes,
             nrow(exclusions),
             paste(nrow(unmatched_edu), "/", nrow(unmatched_inc)),
             paste(nrow(states), "/",
                   sum(states$state_name == states$income_name)))
)
knitr::kable(audit, align = c("l", "r"), booktabs = TRUE, format = "latex",
             linesep = "")

# ---- transform ----
states <- states |>
  mutate(income_k = median_income / 1000,
         income_moe_k = income_moe / 1000)

# ---- summaries ----
summary_table <- data.frame(
  Variable = c("Bachelor's degree or higher (%)",
               "Median household income ($1,000s)"),
  Minimum = c(min(states$bach_pct), min(states$income_k)),
  Median = c(median(states$bach_pct), median(states$income_k)),
  Mean = c(mean(states$bach_pct), mean(states$income_k)),
  Maximum = c(max(states$bach_pct), max(states$income_k)),
  SD = c(sd(states$bach_pct), sd(states$income_k))
)

low_edu <- states |> filter(bach_pct == min(bach_pct))
high_edu <- states |> filter(bach_pct == max(bach_pct))
low_inc <- states |> filter(income_k == min(income_k))
high_inc <- states |> filter(income_k == max(income_k))
r_value <- cor(states$bach_pct, states$income_k)

# ---- tbl-summary ----
knitr::kable(summary_table, digits = 1, booktabs = TRUE, format = "latex",
             linesep = "")

# ---- fig-distributions ----
histogram_data <- bind_rows(
  data.frame(variable = "Bachelor's degree or higher (%)",
             value = states$bach_pct),
  data.frame(variable = "Median household income ($1,000s)",
             value = states$income_k)
)
ggplot(histogram_data, aes(value)) +
  geom_histogram(bins = 10, fill = "#287C8E", colour = "white") +
  facet_wrap(~ variable, scales = "free_x", nrow = 1) +
  labs(x = NULL, y = "Number of states") +
  theme(panel.grid.minor = element_blank())

# ---- fig-relationship ----
p_scatter <- ggplot(states, aes(bach_pct, income_k)) +
  geom_point(colour = "#287C8E", size = 2.2, alpha = 0.85) +
  labs(x = "Adults 25+ with a bachelor's degree or higher (%)",
       y = "Median income ($1,000s)") +
  theme(panel.grid.minor = element_blank())
p_scatter

# ---- model ----
fit_income <- lm(income_k ~ bach_pct, data = states)

# ---- model-results ----
states <- states |>
  mutate(fitted_k = fitted(fit_income),
         residual_k = residuals(fit_income))

b0 <- unname(coef(fit_income)[1])
b1 <- unname(coef(fit_income)[2])
r_squared <- summary(fit_income)$r.squared
rmse_k <- sqrt(mean(states$residual_k^2))
slope_ci <- confint(fit_income, "bach_pct", level = 0.95)

largest_residuals <- states |>
  arrange(desc(abs(residual_k))) |>
  slice_head(n = 4) |>
  select(state_name, bach_pct, income_k, fitted_k, residual_k)

# States labeled in the plot: lowest and highest degree share,
# and the largest positive and negative residuals
label_states <- states |>
  filter(bach_pct == min(bach_pct) | bach_pct == max(bach_pct) |
           residual_k == max(residual_k) | residual_k == min(residual_k))

# ---- fig-fitted-line ----
p_scatter +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#C77032", linewidth = 0.9) +
  geom_text(data = label_states, aes(label = state_name),
            vjust = -0.9, size = 3) +
  scale_x_continuous(expand = expansion(mult = 0.1)) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12)))

# ---- fig-model-checks ----
ggplot(states, aes(fitted_k, residual_k)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
  geom_point(colour = "#287C8E", size = 2, alpha = 0.85) +
  labs(x = "Fitted income ($1,000s)", y = "Residual ($1,000s)") +
  theme(panel.grid.minor = element_blank())

ggplot(states, aes(sample = residual_k)) +
  stat_qq(colour = "#287C8E", size = 2, alpha = 0.85) +
  stat_qq_line(colour = "#C77032") +
  labs(x = "Theoretical normal quantiles",
       y = "Residual quantiles") +
  theme(panel.grid.minor = element_blank())

# ---- export ----
# Save the cleaned and joined tables so results can be checked outside R
write.csv(education, "data/acs2025_education_clean.csv", row.names = FALSE)
write.csv(income, "data/acs2025_income_clean.csv", row.names = FALSE)
write.csv(states, "results/states_joined_analysis.csv", row.names = FALSE)
write.csv(exclusions, "results/exclusions.csv", row.names = FALSE)
write.csv(audit, "results/data_checks.csv", row.names = FALSE)
write.csv(summary_table, "results/descriptive_summary.csv", row.names = FALSE)
write.csv(largest_residuals, "results/largest_residuals.csv",
          row.names = FALSE)
writeLines(capture.output(summary(fit_income)), "results/model_summary.txt")
