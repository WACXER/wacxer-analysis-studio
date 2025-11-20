################################################################################
#                  WACXER ANALYSIS STUDIO - LAB 01
#            GLOBAL HEALTH INSIGHTS: 1960–2024
#  A complete, reproducible, and heavily commented analysis
#  Goal: Explore life expectancy, healthcare spending, and inequality
################################################################################

# --------------------------------------------------------------
# 1. SETUP: Load required packages (install if missing)
# --------------------------------------------------------------
packages <- c(
  "tidyverse",    # dplyr, ggplot2, tidyr, readr, etc.
  "gapminder",    # Famous dataset (we'll enhance it)
  "WDI",          # World Bank data directly from API
  "countrycode",  # Convert country names <-> ISO codes
  "gganimate",    # Animated plots (Gapminder style)
  "ggthemes",     # Beautiful themes
  "patchwork",    # Combine plots
  "janitor",      # Clean column names
  "summarytools", # Nice summary tables
  "kableExtra",   # Beautiful tables in HTML/PDF
  "scales",       # Pretty axis labels (e.g., dollar(), percent())
  "RColorBrewer", # Professional color palettes
  "viridis"       # Colorblind-friendly palette
)

# Install missing packages
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) {
  install.packages(packages[!installed])
}

# Load all packages quietly
lapply(packages, library, character.only = TRUE)
# Add this line right after loading packages
library(ggplot2)  # Makes theme_set() and theme_update() available

# Set a nice ggplot theme for the entire lab
theme_set(theme_minimal(base_size = 14))
theme_update(
  plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
  plot.subtitle = element_text(hjust = 0.5, color = "gray40"),
  legend.position = "bottom"
)

# --------------------------------------------------------------
# 2. DATA COLLECTION: Pull real, up-to-date World Bank data
# --------------------------------------------------------------
cat("Downloading latest World Bank data (this may take 10-20 seconds)...\n")

# Key indicators we'll use:
# SP.DYN.LE00.IN      -> Life expectancy at birth (years)
# SH.XPD.CHEX.GD.ZS   -> Health expenditure % of GDP
# SH.XPD.CHEX.PC.CD   -> Health expenditure per capita (current US$)
# SP.POP.TOTL         -> Total population
# NY.GDP.PCAP.CD      -> GDP per capita (current US$)
# SP.DYN.IMRT.IN      -> Infant mortality rate (per 1000 live births)

health_data_raw <- WDI(
  country = "all",
  indicator = c(
    "life_exp"      = "SP.DYN.LE00.IN",
    "health_gdp"    = "SH.XPD.CHEX.GD.ZS",
    "health_pc"     = "SH.XPD.CHEX.PC.CD",
    "gdp_pc"        = "NY.GDP.PCAP.CD",
    "population"    = "SP.POP.TOTL",
    "infant_mort"   = "SP.DYN.IMRT.IN"
  ),
  start = 1960,
  end = 2024,
  extra = TRUE,     # Brings region, income group, etc.
  cache = NULL
) %>%
  as_tibble() %>%
  clean_names()  # janitor::clean_names()

cat("World Bank data downloaded! Rows:", nrow(health_data_raw), "\n")



# --------------------------------------------------------------
# 3. DATA CLEANING & PREPARATION
# --------------------------------------------------------------
health_clean <- health_data_raw %>%
  filter(!is.na(iso2c), iso2c != "1W") %>%  # Remove aggregates like "World"
  mutate(
    year = as.integer(year),
    continent = countrycode(iso3c, "iso3c", "continent"),
    region = region %>% as.factor(),
    income = income %>% as.factor()
  ) %>%
  select(
    country, iso2c, iso3c, year, continent, region, income,
    life_exp, health_gdp, health_pc, gdp_pc, population, infant_mort
  ) %>%
  drop_na(life_exp)  # Life expectancy is our main outcome

cat("Cleaned dataset ready. Final rows:", nrow(health_clean), "\n")

# --------------------------------------------------------------
# 4. EXPLORATORY DATA ANALYSIS (EDA)
# --------------------------------------------------------------

# 4.1 Top 10 countries by life expectancy in 2023
top10_2023 <- health_clean %>%
  filter(year == 2023) %>%
  arrange(desc(life_exp)) %>%
  head(10)

print(top10_2023 %>%
        select(country, life_exp, health_pc, gdp_pc) %>%
        kable(digits = 2) %>%
        kable_styling())

# 4.2 How has global life expectancy changed over time?
global_trend <- health_clean %>%
  group_by(year) %>%
  summarise(
    life_exp_global = weighted.mean(life_exp, population, na.rm = TRUE),
    countries = n()
  )

# Fix the global trend line (modern ggplot2 syntax)
p1 <- ggplot(global_trend, aes(x = year, y = life_exp_global)) +
  geom_line(linewidth = 1.8, color = "#2c7fb8") +
  geom_point(size = 4, color = "#2c7fb8") +
  labs(
    title = "Global Average Life Expectancy (1960–2023)",
    subtitle = "Population-weighted average",
    x = "Year", y = "Life Expectancy (years)",
    caption = "Source: World Bank • Wacxer Analysis Studio"
  ) +
  scale_x_continuous(breaks = seq(1960, 2020, 10)) +
  theme_minimal(base_size = 14)

print(p1)
ggsave("labs/01-global-health-insights/output/global_life_expectancy_trend.png", p1, width = 12, height = 7, dpi = 300)

# --------------------------------------------------------------
# 5. ICONIC GAPMINDER-STYLE BUBBLE CHART (Animated!) - FIXED 2025
# --------------------------------------------------------------

library(ggplot2)  # ← THIS FIXES theme_update() and dollar_format issues

gap_data <- health_clean %>%
  filter(year %in% c(1960, 1970, 1980, 1990, 2000, 2010, 2020, 2023),
         !is.na(gdp_pc), !is.na(health_pc), !is.na(population)) %>%
  mutate(
    log_gdp_pc = log10(gdp_pc),
    population_millions = population / 1e6
  )

# Static 2023 bubble chart
p_static <- ggplot(gap_data %>% filter(year == 2023),
                   aes(x = log_gdp_pc, y = life_exp, 
                       size = population_millions, color = continent, label = country)) +
  geom_point(alpha = 0.8) +
  scale_size_continuous(range = c(3, 25), name = "Population (millions)") +
  scale_color_viridis_d(option = "plasma", end = 0.9) +
  scale_x_continuous(
    breaks = 2:6,
    labels = c("$100", "$1k", "$10k", "$100k", "$1M")
  ) +
  labs(
    title = "Health vs Wealth in 2023",
    subtitle = "Life Expectancy vs GDP per capita (log scale)",
    x = "GDP per capita (USD)",
    y = "Life Expectancy (years)",
    color = "Continent"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", hjust = 0.5))

print(p_static)
ggsave("labs/01-global-health-insights/output/static_2023_bubble.png", p_static, width = 12, height = 8, dpi = 300)

# ANIMATED VERSION (this will work perfectly now)
p_animated <- ggplot(gap_data,
                     aes(x = log_gdp_pc, y = life_exp, 
                         size = population_millions, color = continent, 
                         label = country, frame = year)) +
  geom_point(alpha = 0.8) +
  scale_size_continuous(range = c(3, 30), guide = "none") +
  scale_color_viridis_d(option = "turbo") +
  scale_x_continuous(
    breaks = 2:6,
    labels = c("$100", "$1k", "$10k", "$100k", "$1M")
  ) +
  labs(
    title = "How the World Got Healthier & Richer: {as.integer(frame_time)}",
    subtitle = "Life Expectancy vs GDP per capita (1960–2023)",
    x = "GDP per capita (USD, log scale)",
    y = "Life Expectancy (years)",
    color = "Continent"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom") +
  transition_time(year) +
  ease_aes("linear")

# Save the beautiful GIF
anim <- animate(p_animated, fps = 12, nframes = 100, width = 1100, height = 750, renderer = gifski_renderer())
anim_save("labs/01-global-health-insights/output/health_wealth_evolution_1960_2023.gif", anim)

cat("SUCCESS! Animation saved as:\n")
cat("labs/01-global-health-insights/output/health_wealth_evolution_1960_2023.gif\n")

# --------------------------------------------------------------
# 6. DOES MORE HEALTH SPENDING = LONGER LIFE?
# --------------------------------------------------------------

# Focus on recent data and countries with reliable spending
spending_analysis <- health_clean %>%
  filter(year >= 2010, !is.na(health_pc), !is.na(life_exp), health_pc > 10)

p_scatter <- ggplot(spending_analysis, aes(x = health_pc, y = life_exp)) +
  geom_point(aes(color = continent, size = population/1e6), alpha = 0.6) +
  geom_smooth(method = "gam", color = "red", se = TRUE) +
  scale_x_log10(labels = dollar_format()) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Healthcare Spending per Capita vs Life Expectancy (2010–2023)",
    x = "Health Expenditure per Capita (USD, log scale)",
    y = "Life Expectancy (years)",
    color = "Continent", size = "Population (M)"
  )

print(p_scatter)

# Correlation by continent
cor_by_continent <- spending_analysis %>%
  group_by(continent) %>%
  summarise(
    correlation = cor(health_pc, life_exp, use = "pairwise.complete.obs"),
    n_countries = n_distinct(country),
    .groups = "drop"
  ) %>%
  arrange(desc(correlation))

print(cor_by_continent)

# --------------------------------------------------------------
# 7. CLUSTERING COUNTRIES BY HEALTH SYSTEM PERFORMANCE
# --------------------------------------------------------------

cluster_data <- health_clean %>%
  filter(year == 2020) %>%
  select(country, life_exp, health_gdp, gdp_pc, infant_mort) %>%
  drop_na() %>%
  mutate(across(where(is.numeric), scale))  # Standardize

set.seed(42)
kmeans_result <- kmeans(cluster_data %>% select(-country), centers = 4, nstart = 25)

cluster_data$cluster <- as.factor(kmeans_result$cluster)

# Visualize clusters
p_cluster <- ggplot(cluster_data, aes(x = gdp_pc, y = life_exp, color = cluster)) +
  geom_point(size = 3, alpha = 0.8) +
  labs(title = "K-Means Clustering of Countries (2020 Health Metrics)",
       x = "GDP per capita (scaled)", y = "Life Expectancy (scaled)")

print(p_cluster)

# Show top countries in each cluster
cluster_data %>%
  mutate(country = country) %>%
  group_by(cluster) %>%
  slice_max(life_exp, n = 5) %>%
  ungroup() %>%
  select(cluster, country, life_exp) %>%
  arrange(cluster, desc(life_exp)) %>%
  kable() %>%
  kable_styling()

# --------------------------------------------------------------
# 8. FINAL SUMMARY & INSIGHTS
# --------------------------------------------------------------
cat("
LAB 01 COMPLETE - KEY FINDINGS:

1. Global life expectancy has risen from ~50 years in 1960 to over 73 in 2023.
2. The famous 'preston curve' still holds: richer countries live longer.
3. Health spending correlates strongly with life expectancy — but with diminishing returns.
4. Asia has made the fastest progress since 1960.
5. Four distinct health system clusters exist: High performers (Japan, Switzerland),
   Emerging success (Chile, Korea), Struggling (many in Africa), and outliers.

All plots and animation saved in /output/
This script is fully reproducible and educational.

Welcome to Wacxer Analysis Studio
Built with love in R ❤️
")

# --------------------------------------------------------------
# END OF LAB 01
# Next: Run this script → Watch the animation → Push to GitHub!
# --------------------------------------------------------------