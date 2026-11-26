# Set the project directory
project_dir <- "C:/Users/aksha/Downloads/Akshaya/Professional/CBAM_Research_Final"

# Load packages
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(patchwork)

# Create a folder for R-generated figures
figure_dir <- file.path(project_dir, "Scripts & Figures", "R_Figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

# Import the final country-year panel
data_file <- file.path(
  project_dir,
  "Clean_data",
  "final_country_year_panel.xlsx"
)

df <- read_excel(data_file)

# Basic checks
glimpse(df)
count(df, export_country)
count(df, year)


# ============================================================
# FIGURE 1: PATENT TRENDS UNDER ALTERNATIVE CLASSIFICATIONS
# ============================================================

# Remove the unnecessary Excel row-number column
df <- df %>%
  select(-any_of("Row"))

# Aggregate publication counts across the five countries
annual_patents <- df %>%
  group_by(year) %>%
  summarise(
    green_steel = sum(green_steel_publications, na.rm = TRUE),
    all_steel = sum(all_steel_publications, na.rm = TRUE),
    other_steel = sum(other_steel_publications, na.rm = TRUE),
    .groups = "drop"
  )

# Convert the three series into indices (2018 = 100)
patent_index <- annual_patents %>%
  mutate(
    green_steel_index = 100 * green_steel / green_steel[year == 2018],
    all_steel_index = 100 * all_steel / all_steel[year == 2018],
    other_steel_index = 100 * other_steel / other_steel[year == 2018]
  ) %>%
  select(year, green_steel_index, all_steel_index, other_steel_index) %>%
  pivot_longer(
    cols = -year,
    names_to = "classification",
    values_to = "index"
  ) %>%
  mutate(
    classification = recode(
      classification,
      green_steel_index = "Green-steel subset",
      all_steel_index = "All steel-related patents",
      other_steel_index = "Other steel-related patents"
    )
  )

# Draw the figure
fig1 <- ggplot(
  patent_index,
  aes(x = year, y = index, colour = classification, group = classification)
) +
  geom_hline(yintercept = 100, colour = "grey80", linewidth = 0.5) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  geom_vline(
    xintercept = 2021,
    linetype = "dashed",
    colour = "grey45",
    linewidth = 0.6
  ) +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(
    labels = label_number(suffix = ""),
    expand = expansion(mult = c(0.05, 0.10))
  ) +
  scale_colour_manual(
    values = c(
      "Green-steel subset" = "#187C80",
      "All steel-related patents" = "#34495E",
      "Other steel-related patents" = "#C28E5C"
    )
  ) +
  labs(
    title = "Patent trends under alternative iron & steel classifications",
    subtitle = "Five major iron & steel exporting economies; 2018 = 100",
    x = NULL,
    y = "Publication index",
    colour = NULL,
    caption = "Dashed line marks the 2021 CBAM proposal year. Descriptive trends, not causal effects."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

# Display the figure
print(fig1)

# Save a high-resolution version
ggsave(
  filename = file.path(figure_dir, "figure1_patent_classification_trends.png"),
  plot = fig1,
  width = 9,
  height = 5.8,
  dpi = 600,
  bg = "white"
)

# Save a vector version for papers and LaTeX
ggsave(
  filename = file.path(figure_dir, "figure1_patent_classification_trends.pdf"),
  plot = fig1,
  width = 9,
  height = 5.8,
  bg = "white"
)


# Check the exact country names first
unique(df$export_country)

# FIGURE 2: Green-steel patent publications by country

fig2 <- ggplot(
  df,
  aes(
    x = year,
    y = green_steel_publications,
    colour = export_country,
    group = export_country
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.2) +
  geom_vline(
    xintercept = 2021,
    linetype = "dashed",
    colour = "grey50",
    linewidth = 0.6
  ) +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(),
    labels = scales::label_comma(),
    expand = expansion(mult = c(0.02, 0.10))
  ) +
  scale_colour_manual(
    values = c(
      "China" = "#34495E",
      "India" = "#187C80",
      "Indonesia" = "#9B8AC4",
      "Rep. of Korea" = "#C28E5C",
      "Türkiye" = "#B85C65"
    ),
    name = "Country"
  ) +
  labs(
    title = "Green iron & steel patent publications by country",
    subtitle = "Annual publication counts, 2018–2024",
    x = NULL,
    y = "Green iron&steel patent publications",
    caption = paste(
      "Dashed line marks the 2021 CBAM proposal year.",
      "Descriptive counts do not measure deployment or emissions reductions."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

print(fig2)

ggsave(
  file.path(figure_dir, "figure2_green_steel_publications_by_country.png"),
  plot = fig2, width = 9, height = 5.8, dpi = 600, bg = "white"
)

ggsave(
  file.path(figure_dir, "figure2_green_steel_publications_by_country.pdf"),
  plot = fig2, width = 9, height = 5.8, bg = "white"
)


# FIGURE 3: Green-steel patent families by country

fig3 <- ggplot(
  df,
  aes(
    x = year,
    y = green_steel_families,
    colour = export_country,
    group = export_country
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.2) +
  geom_vline(
    xintercept = 2021,
    linetype = "dashed",
    colour = "grey50",
    linewidth = 0.6
  ) +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(),
    labels = scales::label_comma(),
    expand = expansion(mult = c(0.02, 0.10))
  ) +
  scale_colour_manual(
    values = c(
      "China" = "#34495E",
      "India" = "#187C80",
      "Indonesia" = "#9B8AC4",
      "Rep. of Korea" = "#C28E5C",
      "Türkiye" = "#B85C65"
    ),
    name = "Country"
  ) +
  labs(
    title = "Green iron & steel patent families by country",
    subtitle = "Annual family counts, 2018–2024",
    x = NULL,
    y = "Green iron&steel patent families",
    caption = paste(
      "Dashed line marks the 2021 CBAM proposal year.",
      "Family counts approximate related inventions, not deployment or emissions reductions."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

print(fig3)

ggsave(
  file.path(figure_dir, "figure3_green_steel_families_by_country.png"),
  plot = fig3, width = 9, height = 5.8, dpi = 600, bg = "white"
)

ggsave(
  file.path(figure_dir, "figure3_green_steel_families_by_country.pdf"),
  plot = fig3, width = 9, height = 5.8, bg = "white"
)



# Recalculate shares; zero denominators become NA
df <- df %>%
  mutate(
    green_steel_publication_share_corrected = if_else(
      all_steel_publications > 0,
      100 * green_steel_publications / all_steel_publications,
      NA_real_
    )
  )

fig4 <- ggplot(
  df,
  aes(
    x = year,
    y = green_steel_publication_share_corrected,
    colour = export_country,
    group = export_country
  )
) +
  geom_line(linewidth = 1, na.rm = TRUE) +
  geom_point(size = 2.2, na.rm = TRUE) +
  geom_vline(
    xintercept = 2021,
    linetype = "dashed",
    colour = "grey50",
    linewidth = 0.6
  ) +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    breaks = scales::breaks_pretty(),
    expand = expansion(mult = c(0.03, 0.10))
  ) +
  scale_colour_manual(
    values = c(
      "China" = "#34495E",
      "India" = "#187C80",
      "Indonesia" = "#9B8AC4",
      "Rep. of Korea" = "#C28E5C",
      "Türkiye" = "#B85C65"
    ),
    name = "Country"
  ) +
  labs(
    title = "Green iron&steel share of iron&steel related patent publications",
    subtitle = "Country-specific annual shares, 2018–2024",
    x = NULL,
    y = "Green-steel publications (% of all steel publications)",
    caption = paste(
      "Dashed line marks the 2021 CBAM proposal year.",
      "Shares are undefined when all-steel publication counts are zero."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

print(fig4)

ggsave(
  file.path(figure_dir, "figure4_green_steel_publication_shares.png"),
  plot = fig4, width = 9, height = 5.8, dpi = 600, bg = "white"
)

ggsave(
  file.path(figure_dir, "figure4_green_steel_publication_shares.pdf"),
  plot = fig4, width = 9, height = 5.8, bg = "white"
)



# FIGURE 5: Pre-CBAM exposure to selected EU steel markets

exposure_df <- df %>%
  distinct(export_country, pre_eu_exposure) %>%
  mutate(
    exposure_pct = pre_eu_exposure,
    country_label = recode(
      export_country,
      "China" = "China",
      "India" = "India",
      "Indonesia" = "Indonesia",
      "Rep. of Korea" = "Republic of Korea",
      "Türkiye" = "Türkiye"
    )
  ) %>%
  arrange(exposure_pct) %>%
  mutate(country_label = factor(country_label, levels = country_label))

fig5 <- ggplot(
  exposure_df,
  aes(x = exposure_pct, y = country_label)
) +
  geom_col(fill = "#187C80", width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f%%", exposure_pct)),
    hjust = -0.15,
    size = 4
  ) +
  scale_x_continuous(
    labels = scales::label_number(suffix = "%"),
    breaks = scales::breaks_pretty(),
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    title = "Pre-CBAM exposure to selected EU iron&steel markets",
    subtitle = "Share of total iron & steel exports directed to five selected EU destinations, 2018–2020",
    x = "Share of iron&steel exports (%)",
    y = NULL,
    caption = paste(
      "Baseline exposure is descriptive.",
      "EU destinations: France, Belgium, Germany, Spain and Italy."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

print(fig5)

ggsave(
  file.path(figure_dir, "figure5_pre_cbam_eu_exposure.png"),
  plot = fig5, width = 9, height = 5.8, dpi = 600, bg = "white"
)

ggsave(
  file.path(figure_dir, "figure5_pre_cbam_eu_exposure.pdf"),
  plot = fig5, width = 9, height = 5.8, bg = "white"
)

# FIGURE 6: Pre-CBAM EU exposure and green-steel patenting

scatter_df <- df %>%
  group_by(export_country) %>%
  summarise(
    avg_green_steel_publications =
      mean(green_steel_publications, na.rm = TRUE),
    pre_eu_exposure = first(pre_eu_exposure),
    .groups = "drop"
  ) %>%
  mutate(
    exposure_pct = pre_eu_exposure,
    country_label = recode(
      export_country,
      "China" = "China",
      "India" = "India",
      "Indonesia" = "Indonesia",
      "Rep. of Korea" = "Republic of Korea",
      "Türkiye" = "Türkiye"
    )
  )

fig6 <- ggplot(
  scatter_df,
  aes(
    x = exposure_pct,
    y = avg_green_steel_publications
  )
) +
  geom_point(
    colour = "#187C80",
    size = 4
  ) +
  geom_text(
    aes(label = country_label),
    nudge_y = 5,
    size = 3.8,
    check_overlap = TRUE
  ) +
  scale_x_continuous(
    labels = scales::label_number(suffix = "%"),
    breaks = scales::breaks_pretty(),
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  scale_y_continuous(
    labels = scales::label_comma(),
    breaks = scales::breaks_pretty(),
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  labs(
    title = "Pre-CBAM EU exposure and green iron&steel patenting",
    subtitle = "Country averages of annual publications, 2018–2024",
    x = "Pre-CBAM exposure to selected EU markets (%)",
    y = "Average annual green iron&steel patent publications",
    caption = paste(
      "Each point represents one country.",
      "Descriptive association only; not a causal estimate."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(colour = "grey35"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "grey25"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )

print(fig6)

ggsave(
  file.path(figure_dir, "figure6_eu_exposure_green_patenting.png"),
  plot = fig6, width = 9, height = 5.8, dpi = 600, bg = "white"
)

ggsave(
  file.path(figure_dir, "figure6_eu_exposure_green_patenting.pdf"),
  plot = fig6, width = 9, height = 5.8, bg = "white"
)

library(readxl)

project_dir <- "C:/Users/aksha/Downloads/Akshaya/Professional/CBAM_Research_Final"

trade_file <- file.path(project_dir, "Raw_data", "Treated_Trade.xlsx")
world_file <- file.path(project_dir, "Raw_data", "World_Trade.xlsx")

trade <- read_excel(trade_file)
world <- read_excel(world_file)

names(trade)
head(trade, 10)

names(world)
head(world, 10)

library(dplyr)

# 1. Which destinations are included in the selected-EU trade file?
trade %>%
  count(partnerDesc, sort = TRUE) %>%
  print(n = Inf)

# 2. Which product codes are included?
trade %>%
  count(cmdCode, cmdDesc, sort = TRUE) %>%
  print(n = Inf)

# 3. Which trade years, exporters and trade flows are included?
trade %>%
  summarise(
    first_year = min(as.numeric(period), na.rm = TRUE),
    last_year = max(as.numeric(period), na.rm = TRUE),
    number_of_rows = n()
  )

trade %>%
  count(reporterDesc, flowDesc, sort = TRUE) %>%
  print(n = Inf)

# 4. Which partners and product codes are included in world trade?
world %>%
  count(partnerDesc, sort = TRUE) %>%
  print(n = Inf)

world %>%
  count(cmdCode, cmdDesc, sort = TRUE) %>%
  print(n = Inf)

world %>%
  count(reporterDesc, flowDesc, sort = TRUE) %>%
  print(n = Inf)

library(dplyr)

eu_partners <- c(
  "Belgium", "France", "Germany", "Italy", "Spain"
)

# Numerator: exports to the five selected EU destinations
eu_baseline <- trade %>%
  mutate(year = as.integer(period)) %>%
  filter(
    year >= 2018, year <= 2020,
    partnerDesc %in% eu_partners
  ) %>%
  group_by(reporterDesc) %>%
  summarise(
    eu_exports = sum(primaryValue, na.rm = TRUE),
    .groups = "drop"
  )

# Denominator: worldwide exports
world_baseline <- world %>%
  mutate(year = as.integer(period)) %>%
  filter(year >= 2018, year <= 2020) %>%
  group_by(reporterDesc) %>%
  summarise(
    world_exports = sum(primaryValue, na.rm = TRUE),
    .groups = "drop"
  )

# Compare the reconstructed ratio with the saved panel
exposure_check <- eu_baseline %>%
  inner_join(world_baseline, by = "reporterDesc") %>%
  mutate(
    reconstructed_exposure_pct =
      100 * eu_exports / world_exports
  ) %>%
  select(
    reporterDesc, eu_exports, world_exports,
    reconstructed_exposure_pct
  )

print(exposure_check, n = Inf)

df %>%
  distinct(export_country, pre_eu_exposure) %>%
  arrange(desc(pre_eu_exposure)) %>%
  print(n = Inf)

df %>%
  select(
    export_country, year,
    steel_eu_trade, world_steel_exports,
    annual_eu_exposure_pct, pre_eu_exposure
  ) %>%
  arrange(export_country, year) %>%
  print(n = 35)


df %>%
  mutate(
    calculated_annual_exposure_pct =
      100 * steel_eu_trade / world_steel_exports,
    exposure_difference =
      annual_eu_exposure_pct - calculated_annual_exposure_pct
  ) %>%
  select(
    export_country,
    year,
    annual_eu_exposure_pct,
    calculated_annual_exposure_pct,
    exposure_difference
  ) %>%
  arrange(export_country, year) %>%
  print(n = 35)


# Install packages if required
install.packages(c("readxl", "dplyr", "ggplot2", "scales"))

library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

# Import the Excel file
trade_data <- read_excel("C:/Users/aksha/Downloads/Akshaya/Professional/CBAM_Research_Final/Raw_data/Treated_Trade.xlsx")

# Aggregate exports to the five EU destinations
trade_trend <- trade_data %>%
  filter(
    refYear >= 2018,
    refYear <= 2024,
    flowDesc == "Export",
    cmdCode %in% c(72, 73),
    partnerDesc %in% c(
      "Belgium", "France", "Germany", "Italy", "Spain"
    )
  ) %>%
  group_by(refYear, reporterDesc) %>%
  summarise(
    total_exports = sum(primaryValue, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    exports_billion = total_exports / 1e9
  )

# Plot the trends for the five exporters
ggplot(
  trade_trend,
  aes(
    x = refYear,
    y = exports_billion,
    color = reporterDesc,
    group = reporterDesc
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  geom_vline(
    xintercept = 2021,
    linetype = "dashed",
    color = "grey40"
  ) +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(
    labels = label_number(accuracy = 0.1)
  ) +
  labs(
    title = "Iron and Steel Exports to Selected EU Markets",
    subtitle = "Combined exports under HS Chapters 72 and 73, 2018–2024",
    x = "Year",
    y = "Export value (US$ billion)",
    color = "Exporting country",
    caption = "Vertical dashed line marks the 2021 CBAM proposal year."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )
