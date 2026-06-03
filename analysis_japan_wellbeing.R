# ============================================================
# The Effects of the Bubble Period and Lost Decade on
# Economic Well-Being in Japan: Empirical Analysis
#
# Master's Thesis — University of Gdańsk, Faculty of Economics
# Mateusz Pieszak
#
# Data: World Bank, OECD (1961–2023)
# Methods: ANOVA, OLS regression, Pearson correlation
# ============================================================

# --- Libraries ----------------------------------------------
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(modelsummary)
library(flextable)
library(broom)

# --- Load data ----------------------------------------------
data <- read_excel("DataMaster.xlsx", sheet = "Completed")

# Rename columns for clarity
data <- data %>%
  rename(
    year              = year,
    unemployment      = `Unenployment %`,
    public_debt       = `Public dept %`,
    PPP               = PPP,
    inflation         = `inflation %`,
    edu_spending      = `Spending on education as percentage of GDP`,
    poverty_rate      = `Poverty rate`,
    avg_work_hours    = `Average working hours`,
    suicide_rate      = `rate per 100 000`,
    dummy_bubble      = `Dummy Bubble Period`,
    dummy_lost        = `Lost Decade`,
    period            = Period,
    pop_over65        = `Population ages 65 %`,
    birth_rate        = `Birth rate`,
    net_migration     = `Net migration`
  ) %>%
  # Recalculate composite group variables (drop Excel formula columns)
  select(-Economic, -Social, -Cultural) %>%
  mutate(
    economic   = rowMeans(select(., unemployment, public_debt, inflation,
                                  edu_spending, dummy_bubble, dummy_lost),
                          na.rm = TRUE),
    social     = rowMeans(select(., poverty_rate, pop_over65, birth_rate),
                          na.rm = TRUE),
    cultural   = rowMeans(select(., avg_work_hours, suicide_rate, net_migration),
                          na.rm = TRUE),
    period     = factor(period, levels = c("before", "Bubble", "Lost", "Now"))
  )

# ============================================================
# TABLE 1: Descriptive Statistics
# ============================================================

desc_vars <- c("PPP", "unemployment", "public_debt", "inflation",
               "edu_spending", "poverty_rate", "avg_work_hours",
               "suicide_rate", "pop_over65", "birth_rate", "net_migration")

desc_labels <- c(
  "PPP (purchasing power parity)",
  "Unemployment (%)",
  "Public debt (% of GDP)",
  "Inflation (%)",
  "Education spending (% of GDP)",
  "Poverty rate (%)",
  "Average working hours",
  "Suicide rate (per 100,000)",
  "Population aged 65+ (%)",
  "Birth rate",
  "Net migration"
)

desc_stats <- data %>%
  select(all_of(desc_vars)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarise(
    N    = sum(!is.na(value)),
    Mean = round(mean(value, na.rm = TRUE), 2),
    SD   = round(sd(value,   na.rm = TRUE), 2),
    Min  = round(min(value,  na.rm = TRUE), 2),
    Max  = round(max(value,  na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(Variable = desc_labels[match(variable, desc_vars)]) %>%
  select(Variable, N, Mean, SD, Min, Max)

table1 <- desc_stats %>%
  gt() %>%
  tab_header(title = md("**Table 1. Descriptive Statistics**")) %>%
  cols_align(align = "center", columns = c(N, Mean, SD, Min, Max)) %>%
  tab_source_note("Source: World Bank, OECD. Own elaboration.")

print(table1)

# ============================================================
# TABLE 2: ANOVA — PPP across historical periods
# ============================================================
# Tests whether economic well-being (PPP) differed significantly
# across the pre-bubble, bubble, lost decade, and post-lost-decade periods.

anova_model <- aov(PPP ~ period, data = data)
anova_summary <- summary(anova_model)

cat("\n=== ANOVA: PPP across periods ===\n")
print(anova_summary)

# Period means
period_means <- data %>%
  group_by(period) %>%
  summarise(
    N           = n(),
    Mean_PPP    = round(mean(PPP, na.rm = TRUE), 0),
    SD_PPP      = round(sd(PPP,   na.rm = TRUE), 0),
    .groups = "drop"
  )

table2 <- period_means %>%
  gt() %>%
  tab_header(title = md("**Table 2. Mean PPP by Historical Period**")) %>%
  cols_label(
    period   = "Period",
    N        = "N (years)",
    Mean_PPP = "Mean PPP",
    SD_PPP   = "Std. Dev."
  ) %>%
  cols_align(align = "center", columns = c(N, Mean_PPP, SD_PPP)) %>%
  tab_source_note("Source: OECD. ANOVA F-statistic reported in text.")

print(table2)

# ============================================================
# TABLE 3: OLS Model 1 — Grouped variables
# ============================================================
# Three composite groups (economic, social, cultural) as predictors of PPP.
# All variables are standardised to allow comparison of coefficients.

data_scaled <- data %>%
  mutate(
    PPP_s        = scale(PPP)[,1],
    economic_s   = scale(economic)[,1],
    social_s     = scale(social)[,1],
    cultural_s   = scale(cultural)[,1]
  )

ols1 <- lm(PPP_s ~ economic_s + social_s + cultural_s, data = data_scaled)

cat("\n=== OLS Model 1: Grouped variables (standardised) ===\n")
print(summary(ols1))

# ============================================================
# TABLE 4: OLS Model 2 — Individual variables
# ============================================================
# Individual predictors: birth rate, public debt, lost decade dummy,
# inflation, net migration, suicide rate, working hours, unemployment,
# education spending, poverty rate, population 65+.

ols2 <- lm(PPP ~ birth_rate + public_debt + dummy_lost + inflation +
             net_migration + suicide_rate + avg_work_hours +
             unemployment + edu_spending + poverty_rate + pop_over65,
           data = data)

cat("\n=== OLS Model 2: Individual variables ===\n")
print(summary(ols2))

# Combined regression table (Models 1 & 2)
modelsummary(
  list(
    "Model 1: Grouped variables (std.)" = ols1,
    "Model 2: Individual variables"     = ols2
  ),
  coef_map = c(
    "economic_s"    = "Economic (composite, std.)",
    "social_s"      = "Social (composite, std.)",
    "cultural_s"    = "Cultural (composite, std.)",
    "birth_rate"    = "Birth rate",
    "public_debt"   = "Public debt (% GDP)",
    "dummy_lost"    = "Lost Decade (dummy)",
    "inflation"     = "Inflation (%)",
    "net_migration" = "Net migration",
    "suicide_rate"  = "Suicide rate",
    "avg_work_hours"= "Average working hours",
    "unemployment"  = "Unemployment (%)",
    "edu_spending"  = "Education spending (% GDP)",
    "poverty_rate"  = "Poverty rate",
    "pop_over65"    = "Population aged 65+ (%)"
  ),
  statistic  = "({std.error})",
  stars      = TRUE,
  gof_omit   = "AIC|BIC|Log.Lik",
  title      = "Table 3 & 4. OLS Regression Results — Determinants of Economic Well-Being (PPP)",
  notes      = "Standard errors in parentheses. Model 1 uses standardised variables. Source: World Bank, OECD.",
  output     = "flextable"
) %>%
  flextable::set_caption("OLS Regression Results")

# ============================================================
# TABLE 5: Pearson Correlation Matrix
# ============================================================

cor_vars <- c("PPP", "unemployment", "public_debt", "inflation",
              "edu_spending", "poverty_rate", "avg_work_hours",
              "suicide_rate", "pop_over65", "birth_rate", "net_migration",
              "dummy_bubble", "dummy_lost")

cor_labels <- c("PPP", "Unemployment", "Public debt", "Inflation",
                "Edu. spending", "Poverty rate", "Work hours",
                "Suicide rate", "Pop. 65+", "Birth rate",
                "Net migration", "Bubble (d)", "Lost Decade (d)")

cor_matrix <- cor(data[, cor_vars], use = "pairwise.complete.obs") %>%
  round(2)

rownames(cor_matrix) <- cor_labels
colnames(cor_matrix) <- cor_labels

cat("\n=== Pearson Correlation Matrix ===\n")
print(cor_matrix)

# Export as gt table (upper triangle only for readability)
cor_df <- as.data.frame(cor_matrix) %>%
  tibble::rownames_to_column("Variable")

table5 <- cor_df %>%
  gt() %>%
  tab_header(title = md("**Table 5. Pearson Correlation Matrix**")) %>%
  tab_source_note("Note: Pairwise complete observations. Source: World Bank, OECD.") %>%
  data_color(
    columns = -Variable,
    method  = "numeric",
    palette = c("#d73027", "#fee090", "#ffffff", "#e0f3f8", "#4575b4"),
    domain  = c(-1, 1)
  )

print(table5)

# ============================================================
# FIGURE 1: PPP over time by period (optional visualisation)
# ============================================================

period_colors <- c(
  "before" = "#2166ac",
  "Bubble" = "#d73027",
  "Lost"   = "#fc8d59",
  "Now"    = "#1a9641"
)

ggplot(data, aes(x = year, y = PPP / 1e6, color = period, group = 1)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = period_colors,
    labels = c("Before bubble", "Bubble period", "Lost Decade", "Post-2002"),
    name   = "Period"
  ) +
  scale_y_continuous(labels = scales::label_number(suffix = "M")) +
  labs(
    title    = "Figure 1. Japan — Purchasing Power Parity (1961–2023)",
    subtitle = "Shaded areas indicate the Bubble Period and Lost Decade",
    x        = "Year",
    y        = "PPP (millions JPY)",
    caption  = "Source: OECD. Own elaboration."
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave("ppp_over_time.png", width = 10, height = 5, dpi = 150)
cat("\nFigure saved as ppp_over_time.png\n")

cat("\n=== Analysis complete ===\n")
