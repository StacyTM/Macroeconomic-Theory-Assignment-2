# ECON 8030 Macroeconomic Theory, Project 2
# Business Fluctuations and Firm-Level Responses to Economic Crises
# Tanner Stacy, Fall 2025

# Countries selected: United States, Germany, Japan

# Data sources:
# Penn World Table v10.01
# OECD Data Explorer
# Compustat, Accessed via WDRS

# Loading necessary packages
library(tidyverse)
library(mFilter)
library(scales)
library(knitr)


# Part 1
# Load Penn World Table data
pwt1001 <- read.csv("pwt1001.csv")

# Filter PWT to selected countries to prevent having to filter later on
target_countries <- c("USA","DEU","JPN")
filtered_pwt <- pwt1001 %>% filter(countrycode %in% target_countries)

# Create individual dfs for selected countries using 3-letter ISO country codes
# This is for HP filter application on a per-country basis
USA <- c("USA")
DEU <- c("DEU")
JPN <- c("JPN")

USA_pwt <- pwt1001 %>% filter(countrycode %in% USA)
JPN_pwt <- pwt1001 %>% filter(countrycode %in% JPN)
DEU_pwt <- pwt1001 %>% filter(countrycode %in% DEU)

# Clean and filter PWT to year and real GDP for HP filter
USA_Clean_GDP <- USA_pwt %>%
  select(year, rgdpo) %>%
  mutate(year = as.integer(year)) %>%
  arrange(year)

DEU_Clean_GDP <- DEU_pwt %>%
  select(year, rgdpo) %>%
  mutate(year = as.integer(year)) %>%
  arrange(year)

JPN_Clean_GDP <- JPN_pwt %>%
  select(year, rgdpo) %>%
  mutate(year = as.integer(year)) %>%
  arrange(year)

# Create time series values - GDP
USA_GDP_ts <- ts(USA_Clean_GDP$rgdpo, start = min(USA_Clean_GDP$year), frequency = 1)
DEU_GDP_ts <- ts(DEU_Clean_GDP$rgdpo, start = min(DEU_Clean_GDP$year), frequency = 1)
JPN_GDP_ts <- ts(JPN_Clean_GDP$rgdpo, start = min(JPN_Clean_GDP$year), frequency = 1)

# Create HP filtered DFs
USA_hp_GDP <- hpfilter(USA_GDP_ts, freq = 100)
DEU_hp_GDP <- hpfilter(DEU_GDP_ts, freq = 100)
JPN_hp_GDP <- hpfilter(JPN_GDP_ts, freq = 100)

# Plot % Deviation from trend - GDP
# These individual plots went unused in the project in favor of a combined plot
USA_hp_GDP_pct <- data.frame(
year = as.numeric(time(USA_hp_GDP$trend)),
pct = 100 * (as.numeric(USA_hp_GDP$cycle) / as.numeric(USA_hp_GDP$trend))
)

ggplot(USA_hp_GDP_pct, aes(x = year, y = pct)) +
geom_hline(yintercept = 0, color = "black", linewidth = 1) +
geom_line(color = "blue", linewidth = 1.2) +
scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
labs(x = "Year", y = "% Deviation from Trend",
title = "USA GDP Cyclical Component (% Deviation from Trend)") +
theme_minimal()

DEU_hp_GDP_pct <- data.frame(
  year = as.numeric(time(DEU_hp_GDP$trend)),
  pct = 100 * (as.numeric(DEU_hp_GDP$cycle) / as.numeric(DEU_hp_GDP$trend))
)

ggplot(DEU_hp_GDP_pct, aes(x = year, y = pct)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  geom_line(color = "blue", linewidth = 1.2) +
  scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  labs(x = "Year", y = "% Deviation from Trend",
       title = "Germany GDP Cyclical Component (% Deviation from Trend)") +
  theme_minimal()

JPN_hp_GDP_pct <- data.frame(
  year = as.numeric(time(JPN_hp_GDP$trend)),
  pct = 100 * (as.numeric(JPN_hp_GDP$cycle) / as.numeric(JPN_hp_GDP$trend))
)

ggplot(JPN_hp_GDP_pct, aes(x = year, y = pct)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  geom_line(color = "blue", linewidth = 1.2) +
  scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  labs(x = "Year", y = "% Deviation from Trend",
       title = "Japan GDP Cyclical Component (% Deviation from Trend)") +
  theme_minimal()

# Add country codes to each hp df to prepare joins
USA_hp_GDP_pct$countrycode <- "USA"
DEU_hp_GDP_pct$countrycode <- "DEU"
JPN_hp_GDP_pct$countrycode <- "JPN"

# Join dfs
full_hp_gdp_pct <- bind_rows(USA_hp_GDP_pct, DEU_hp_GDP_pct, JPN_hp_GDP_pct)

# Plot combined df
combined_hp_plot <- ggplot(data = full_hp_gdp_pct, aes(x = year, y = pct, color = countrycode, group = countrycode)) +
  labs(title = "rGDP Cyclical Component by Country", x = "Year", y = "% Deviation from Trend") +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  geom_line(linewidth = 1.2) +
  scale_y_continuous(labels = label_number(accuracy = 1, suffix = "%")) +
  scale_color_discrete(name = "Country") +
  theme_minimal()

print(combined_hp_plot)

# Load interest rate data
int_rates <- read.csv("int_rates.csv")

# Filter to relevant columns for ease/readability. This is mostly for the join later.
int_rates <- int_rates %>% select(countrycode, year, int_rate)

# Join interest rate df to PWT df
data_full <- filtered_pwt %>%
  left_join(int_rates, by = c("countrycode","year"))

# Calculate percentage of total population employed for summary statistics (total employment / total population)
data_full$emp_pop <- (data_full$emp / data_full$pop)

# Creating log scale versions of appropriate variables for volatility summaries:
# rgdpo, ccon, and cn
data_full$l_rgdpo <- log(data_full$rgdpo)
data_full$l_rconna <- log(data_full$rconna)
data_full$l_rnna <- log(data_full$rnna)

# Preparing list of relevant variables for calculating and printing std deviation and correlation statistics
vars <- c("l_rgdpo","avh","emp_pop","l_rconna","l_rnna","int_rate")

# Converting avh (average hours worked per person engaged in the economy) to numeric values
data_full$avh <- as.numeric(gsub(",", "", data_full$avh))

# Creating table with aforementioned statistics
summ_tbl <- data_full %>%
  select(countrycode, all_of(vars)) %>%
  mutate(l_rgdpo_ref = l_rgdpo) %>% # This is to have a copy of l_rgdpo for correlations later
  pivot_longer(cols = all_of(vars), names_to = "series", values_to = "val") %>%
  group_by(countrycode, series) %>%
  summarise(
    sd            = sd(val, na.rm = TRUE),
    corr_to_l_rGDP  = cor(val, l_rgdpo_ref, use = "pairwise.complete.obs"), # In case some rows have missing data
    sd_l_rGDP        = sd(l_rgdpo_ref, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(rel_sd = sd / sd_l_rGDP) %>%
  arrange(countrycode, factor(series, levels = vars)) %>%
  select(countrycode, series, sd, rel_sd, corr_to_l_rGDP)

# Create and print country-specific summary tables
USA_summ_tbl <- summ_tbl %>% filter(countrycode == "USA") %>% select(-countrycode)
DEU_summ_tbl <- summ_tbl %>% filter(countrycode == "DEU") %>% select(-countrycode)
JPN_summ_tbl <- summ_tbl %>% filter(countrycode == "JPN") %>% select(-countrycode)

# Print Summary Tables
USA_summ_tbl %>%
  kable(digits = 2, align = "lrrr", caption = "USA summary stats")
DEU_summ_tbl %>%
  kable(digits = 2, align = "lrrr", caption = "DEU summary stats")
JPN_summ_tbl %>%
  kable(digits = 2, align = "lrrr", caption = "JPN summary stats")


# Part 2
# Japan's "Lost Decade" and GFC
# Continuing to use the filtered PWT for Japan

# Calculate rGDP per capita
JPN_pwt$rgdpopc <- JPN_pwt$rgdpo / JPN_pwt$pop

# Plot rGDP per capita with lines noting beginning and end of the Lost Decade and GFC
rgdpopc_plot <- ggplot(data = JPN_pwt, aes(x = year, y = rgdpopc)) + 
  geom_line(linewidth = 2) + 
  geom_vline(xintercept = as.integer(c("1991", "2001", "2007", "2009")), linetype = "dashed") +
  scale_y_continuous(labels = comma) + 
  labs(title="Japan - Real GDP Per Capita", x="Year", y="rGDP per Capita, 2017 USD") + 
  theme_minimal()

print(rgdpopc_plot)

# Plot capital stock
rnna_plot <- ggplot(data = JPN_pwt, aes(x = year, y = rnna)) + 
  geom_line(linewidth = 2) + 
  geom_vline(xintercept = as.integer(c("1991", "2001", "2007", "2009")), linetype = "dashed") +
  scale_y_continuous(labels = comma) + 
  labs(title="Japan - Capital Stock", x="Year", y="Capital Stock, 2017 USD") + 
  theme_minimal()

print(rnna_plot)

# Calculate and plot total employment rates
JPN_pwt$emp_pop <- (JPN_pwt$emp / JPN_pwt$pop)

emp_pop_plot <- ggplot(data = JPN_pwt, aes(x = year, y = emp_pop)) + 
  geom_line(linewidth = 2) + 
  geom_vline(xintercept = as.integer(c("1991", "2001", "2007", "2009")), linetype = "dashed") +
  scale_y_continuous(labels = comma) + 
  labs(title="Japan - Total Employment Rate", x="Year", y="Rate") + 
  theme_minimal()

print(emp_pop_plot)

# Load IMF data (investment rates, % GDP)
weo <- read_csv("weo.csv")

# Plot inv rates
inv_plot <- ggplot(data = weo, aes(x = year, y = inv_rate)) + 
  geom_line(linewidth = 2) + 
  geom_vline(xintercept = as.integer(c("1991", "2001", "2007", "2009")), linetype = "dashed") +
  labs(title="Japan - Investment Rate, Pct of GDP", x="Year", y="Investment Pct of GDP") + 
  theme_minimal()

print(inv_plot)


# Part 3
# Load .csv Compustat output
compustat <- read_csv("compustat.csv")

# Clean date field from chr to Date
compustat <- compustat %>% mutate(datadate = as.Date(datadate, format = "%m/%d/%Y"))

# Create categorical variables
# size_group -> firm size based on median asset total by industry and date
# size_ind_group -> concatenated size and industry variable
# gfc_period -> date categorization for before, during, and after GFC
compustat <- compustat %>%
  group_by(indfmt, datadate) %>%
  mutate(
    size_group = if_else(atq >= median(atq[!is.na(atq) & atq != 0], na.rm = TRUE),"L", "S"),
    size_ind_group = paste(size_group, indfmt, sep = "-"),
    gfc_period = case_when(
      datadate < "2007-10-01" ~ "Pre",
      datadate < "2009-07-01" ~ "During",
      TRUE ~ "Post"
      )
    ) %>%
  ungroup()

# Create calculated variables - mutates separated for readability
# dter -> debt to equity ratio
# cr -> current ratio (INDL only)
# t_rev -> total revenue
# t_inv -> total investment
compustat <- compustat %>%
  mutate(
    dter = if_else(!is.na(ceqq) & !is.null(ceqq), (dlcq + dlttq)/ceqq, NA_real_),
    cr = if_else(!is.na(dlcq) & !is.null(dlcq), actq/dlcq, NA_real_),
    t_rev = rowSums(across(c(revtq, tcorq)), na.rm = TRUE),
    t_inv = rowSums(across(c(ivltq, ivstq, istq)), na.rm = TRUE)
    )

# Create a dataframe with median values for relevant variables for visualization
compustat_med <- compustat %>%
  filter(!is.na(size_group)) %>%
  group_by(datadate, size_ind_group) %>%
  summarise(
    med_dter = median(dter, na.rm = TRUE),
    med_cr = median(cr, na.rm = TRUE),
    med_t_rev = median(t_rev, na.rm = TRUE),
    med_t_inv = median(t_inv, na.rm = TRUE),
    .groups = "drop"
    )

# Create plots with lines showing the beginning and end of GFC
# Smoothed debt-to-equity ratio
ggplot(compustat_med, aes(x = datadate, y = med_dter, color = size_ind_group)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.25, linewidth = 1.1) +
  geom_vline(xintercept = as.Date(c("2007-10-01", "2009-07-01")), linetype = "dashed") +
  labs(
    title = "Median Debt-To-Equity Ratio by Firm Size and Industry",
    x = "Date", 
    y = "Median Ratio", 
    color = "Group"
    ) +
  theme_minimal()

# Smoothed current ratio (INDL only)
ggplot(compustat_med, aes(x = datadate, y = med_cr, color = size_ind_group)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.25, linewidth = 1.1) +
  geom_vline(xintercept = as.Date(c("2007-10-01", "2009-07-01")), linetype = "dashed") +
  labs(
    title = "Median Current Ratio by Firm Size - Industrial Firms",
    x = "Date", 
    y = "Median Ratio", 
    color = "Group"
  ) +
  theme_minimal()

# Smoothed quarterly revenue
ggplot(compustat_med, aes(x = datadate, y = med_t_rev, color = size_ind_group)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.25, linewidth = 1.1) +
  geom_vline(xintercept = as.Date(c("2007-10-01", "2009-07-01")), linetype = "dashed") +
  labs(
    title = "Median Quarterly Revenue by Firm Size and Industry (Standardized)",
    x = "Date", 
    y = "Median Revenue", 
    color = "Group"
  ) +
  theme_minimal()

# Smoothed quarterly investment
ggplot(compustat_med, aes(x = datadate, y = med_t_inv, color = size_ind_group)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.25, linewidth = 1.1) +
  geom_vline(xintercept = as.Date(c("2007-10-01", "2009-07-01")), linetype = "dashed") +
  labs(
    title = "Median Quarterly Investment by Firm Size and Industry (Standardized)",
    x = "Date", 
    y = "Median Investment", 
    color = "Group"
  ) +
  theme_minimal()