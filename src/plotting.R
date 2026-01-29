###############################################################################
# 0) Setup: Load packages and import data
###############################################################################

# Load core packages
library(readxl)
library(dplyr)
library(ggplot2)
library(forcats)
library(scales)
library(ggbreak)
library(ggtext)

# Read input data (Sheet 1 = main dataset; Sheet 2 = step2 dataset)
data  <- read_excel("~/MentalHealth-MH/data/data.xlsx", sheet = 1)
step2 <- read_excel("~/MentalHealth-MH/data/data.xlsx", sheet = 2)

###############################################################################
# 1) Pre-processing: Filter out indicators with all beta_1 values missing
###############################################################################

# Remove indicators for which ALL beta_1 values are NA (across all income groups)
data_filtered <- data %>%
  group_by(indicator) %>%
  filter(!all(is.na(beta_1))) %>%
  ungroup()

###############################################################################
# 2) Panel 1: Mental disorders (standardized betas within each indicator)
###############################################################################

# 2.1 Define Panel 1 indicators (mental disorders outcomes)
panel1_indicators <- c(
  "Anxiety disorders (DALYs)",
  "Anxiety disorders (Prevalence)",
  "Bipolar disorder (DALYs)",
  "Bipolar disorder (Prevalence)",
  "Eating disorders (DALYs)",
  "Eating disorders (Prevalence)",
  "Schizophrenia (DALYs)",
  "Schizophrenia (Prevalence)"
)

# 2.2 Filter the dataset to Panel 1 indicators only
panel1_data <- data_filtered %>%
  filter(indicator %in% panel1_indicators)

# 2.3 Standardize beta_1 within each indicator (z-score per indicator)
panel1_scaled <- panel1_data %>%
  group_by(indicator) %>%
  mutate(beta_1_std_within_indicator = scale(beta_1)[, 1]) %>%
  ungroup()

# 2.4 Set income_level factor order (from low to high, as desired)
panel1_scaled$income_level <- factor(
  panel1_scaled$income_level,
  levels = c("Low income", "Lower middle income", "Upper middle income", "High income")
)

# 2.5 Create helper columns for plotting (abbreviations, type, category, y-axis labels)
panel1_scaled <- panel1_scaled %>%
  mutate(
    # Income group abbreviations
    income_abbr = case_when(
      income_level == "High income" ~ "HIC",
      income_level == "Upper middle income" ~ "UMIC",
      income_level == "Lower middle income" ~ "LMIC",
      income_level == "Low income" ~ "LIC"
    ),
    # Outcome type inferred from indicator label
    type = ifelse(grepl("DALYs", indicator), "DALYs", "Prevalence"),
    # Category name without suffix (DALYs/Prevalence)
    category = gsub(" \\(DALYs\\)| \\(Prevalence\\)", "", indicator),
    # Y-axis label combines income abbreviation and outcome type
    income_type_y = paste0(income_abbr, " (", type, ")")
  )

# 2.6 Define the desired order for the y-axis factor (HIC -> LIC, and DALYs/Prevalence within each)
income_abbr_levels <- c("HIC", "UMIC", "LMIC", "LIC")
type_levels <- c("DALYs", "Prevalence")

income_type_y_levels <- as.vector(sapply(
  income_abbr_levels,
  function(x) paste0(x, " (", type_levels, ")")
))

panel1_scaled$income_type_y <- factor(
  panel1_scaled$income_type_y,
  levels = income_type_y_levels
)

# 2.7 Custom colors by income_level (optional)
custom_colors <- c(
  "High income" = "#540d6e",           # purple
  "Upper middle income" = "#ee4266",   # pink/red
  "Lower middle income" = "#ffd23f",   # yellow/gold
  "Low income" = "#3bceac"             # turquoise
)

# 2.8 Plot Panel 1 (faceted by disorder category)
ggplot(
  panel1_scaled,
  aes(
    x = beta_1_std_within_indicator,
    y = income_type_y,
    color = income_level,
    shape = type
  )
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.5) +
  geom_point(size = 3, alpha = 0.85) +
  facet_wrap(~category, ncol = 1, scales = "free_x") +
  labs(
    x = "Standardized Beta",
    y = NULL,
    color = NULL,
    shape = NULL
    # title = "Socioeconomic Gradients in Mental Health Indicators",
    # subtitle = "Estimates stratified by income group (HIC, UMIC, LMIC, LIC) and outcome type"
  ) +
  scale_color_manual(values = custom_colors) +
  scale_shape_manual(values = c(16, 17)) +
  theme_classic(base_size = 11, base_family = "Arial") +
  theme(
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.4),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(0.15, "cm"),
    axis.text = element_text(color = "black", size = 7),
    axis.text.y = element_text(size = 6.5, margin = margin(r = 3)),
    axis.title.x = element_text(margin = margin(t = 5), size = 8, face = "bold"),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray40", margin = margin(b = 8)),
    strip.background = element_blank(),
    strip.text = element_text(size = 7, face = "bold", color = "black"),
    legend.position = "right",
    legend.direction = "vertical",
    legend.key = element_blank(),
    legend.text = element_text(size = 9),
    legend.spacing.x = unit(0.3, "cm"),
    plot.margin = margin(10, 20, 10, 15)
  )

###############################################################################
# 3) Panel 2: Mental health infrastructure (raw beta_1; lollipop style)
###############################################################################

# 3.1 Define infrastructure indicators (Panel 2)
infra_indicators <- c(
  "Beds for mental health in general hospitals (per 100,000)",
  "Beds in community residential facilities (per 100,000)",
  "Beds in mental hospitals (per 100,000)",
  "Mental health outpatient facilities (per 100,000)",
  "Mental health units in general hospitals (per 100,000)"
)

# 3.2 Filter the dataset to infrastructure indicators and create income abbreviations
data_infra <- data_filtered %>%
  filter(indicator %in% infra_indicators) %>%
  mutate(
    income_abbr = case_when(
      income_level == "High income" ~ "HIC",
      income_level == "Upper middle income" ~ "UMIC",
      income_level == "Lower middle income" ~ "LMIC",
      income_level == "Low income" ~ "LIC"
    )
  )

# 3.3 Set factor order for y-axis and facet order
data_infra$income_abbr <- factor(data_infra$income_abbr, levels = c("HIC", "UMIC", "LMIC", "LIC"))
data_infra$indicator   <- factor(data_infra$indicator, levels = infra_indicators)

# 3.4 Custom colors for income abbreviations (optional)
infra_colors <- c(
  "HIC" = "#540d6e",   # purple
  "UMIC" = "#ee4266",  # pink/red
  "LMIC" = "#ffd23f",  # gold
  "LIC" = "#3bceac"    # turquoise
)

# 3.5 Plot Panel 2 (faceted by indicator; lollipop segments)
ggplot(
  data_infra,
  aes(
    x = beta_1,
    y = income_abbr,
    color = income_abbr
  )
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.6) +
  geom_segment(aes(x = 0, xend = beta_1, y = income_abbr, yend = income_abbr),
               linewidth = 1.1, color = "gray60") +
  geom_point(size = 3.2, alpha = 0.92) +
  facet_wrap(~indicator, ncol = 1, scales = "free_x") +
  labs(
    x = "β coefficient",
    y = NULL,
    color = "Income group"
  ) +
  scale_color_manual(values = infra_colors) +
  theme_classic(base_size = 12, base_family = "Arial") +
  theme(
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.4),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(0.13, "cm"),
    axis.text = element_text(color = "black", size = 7),
    axis.text.y = element_text(size = 7, margin = margin(r = 3)),
    axis.title.x = element_text(margin = margin(t = 10), size = 10, face = "bold"),
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 9, hjust = 0.5, color = "gray40", margin = margin(b = 8)),
    strip.background = element_blank(),
    strip.text = element_text(size = 9, face = "bold", color = "black"),
    legend.position = "none",
    legend.direction = "horizontal",
    legend.key = element_blank(),
    legend.text = element_text(size = 10),
    legend.spacing.x = unit(0.3, "cm"),
    plot.margin = margin(10, 20, 10, 15),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1) # x-axis label tilt
  )

###############################################################################
# 4) Panel 3: Subjective well-being (raw beta_1; lollipop style)
###############################################################################

# 4.1 Define subjective well-being indicators (Panel 3)
wellbeing_indicators <- c(
  "Self-reported life satisfaction",
  "Share of people who say they are happy"
)

# 4.2 Filter the dataset to well-being indicators and create income abbreviations
data_wellbeing <- data_filtered %>%
  filter(indicator %in% wellbeing_indicators) %>%
  mutate(
    income_abbr = case_when(
      income_level == "High income" ~ "HIC",
      income_level == "Upper middle income" ~ "UMIC",
      income_level == "Lower middle income" ~ "LMIC",
      income_level == "Low income" ~ "LIC"
    )
  )

# 4.3 Set factor order for y-axis and facet order
data_wellbeing$income_abbr <- factor(data_wellbeing$income_abbr, levels = c("HIC", "UMIC", "LMIC", "LIC"))
data_wellbeing$indicator   <- factor(data_wellbeing$indicator, levels = wellbeing_indicators)

# 4.4 Use the same color palette as Panel 2 (optional)
wellbeing_colors <- c(
  "HIC" = "#540d6e",   # purple
  "UMIC" = "#ee4266",  # pink/red
  "LMIC" = "#ffd23f",  # gold
  "LIC" = "#3bceac"    # turquoise
)

# 4.5 Plot Panel 3 (faceted by indicator; lollipop segments)
ggplot(
  data_wellbeing,
  aes(
    x = beta_1,
    y = income_abbr,
    color = income_abbr
  )
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray70", linewidth = 0.6) +
  geom_segment(aes(x = 0, xend = beta_1, y = income_abbr, yend = income_abbr),
               linewidth = 1.1, color = "gray60") +
  geom_point(size = 3.2, alpha = 0.92) +
  facet_wrap(~indicator, ncol = 1, scales = "free_x") +
  labs(
    x = "β coefficient",
    y = NULL,
    color = "Income group"
  ) +
  scale_color_manual(values = infra_colors) +
  theme_classic(base_size = 12, base_family = "Arial") +
  theme(
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.4),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(0.13, "cm"),
    axis.text = element_text(color = "black", size = 7),
    axis.text.y = element_text(size = 7, margin = margin(r = 3)),
    axis.title.x = element_text(margin = margin(t = 10), size = 10, face = "bold"),
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 9, hjust = 0.5, color = "gray40", margin = margin(b = 8)),
    strip.background = element_blank(),
    strip.text = element_text(size = 9, face = "bold", color = "black"),
    legend.position = "none",
    legend.direction = "horizontal",
    legend.key = element_blank(),
    legend.text = element_text(size = 10),
    legend.spacing.x = unit(0.3, "cm"),
    plot.margin = margin(10, 20, 10, 15),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1) # x-axis label tilt
  )