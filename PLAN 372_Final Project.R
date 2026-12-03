### Multifamily Housing Supply and Rent Growth

library(tidyverse)
library(readxl)

### Importing and cleaning the historical data
raw_data <- read_excel('/Users/grantdevaney/Downloads/UNC Courses/PLAN 372/Final Project/DataExport.xlsx')

# Selecting the columns needed for the analysis
housing <- raw_data %>%
  select(
    `Geography Name`,
    Period,
    `Gross Delivered Units`,
    `Inventory Units`,
    `Absorption Units`,
    `Market Asking Rent Growth`,
    `Market Effective Rent Growth`,
    `Vacancy Rate`
  )

# Renaming columns to make them easier to reference
housing <- housing %>%
  rename(
    market = `Geography Name`,
    period = Period,
    deliveries = `Gross Delivered Units`,
    inventory = `Inventory Units`,
    absorption = `Absorption Units`,
    asking_growth = `Market Asking Rent Growth`,
    effective_growth = `Market Effective Rent Growth`,
    vacancy = `Vacancy Rate`
  )

# Separating the year and quarter from the period column
housing <- housing %>%
  mutate(
    year = as.integer(substr(period, 1, 4)),
    quarter = as.integer(substr(period, 7, 7))
  )

# Keeping historical observations from 2016 through 2025
housing <- housing %>%
  filter(year >= 2016, year <= 2025)

# Shortening market names and converting decimal rates to percentages
housing <- housing %>%
  mutate(
    market = str_remove(market, " - NC USA"),
    asking_growth = asking_growth * 100,
    effective_growth = effective_growth * 100,
    vacancy = vacancy * 100
  )

# Sorting observations chronologically within each market
housing <- housing %>%
  arrange(market, year, quarter)

# Checking the sample, duplicates, missing values, and variable ranges
View(housing)
nrow(housing)
count(housing, market)
sum(duplicated(housing[c("market", "period")]))
colSums(is.na(housing))
summary(housing)

### Creating beginning inventory and future rent growth within each market
housing <- housing %>%
  group_by(market) %>%
  mutate(
    beginning_inventory = lag(inventory),
    supply_rate = 100 * deliveries / beginning_inventory,
    absorption_rate = 100 * absorption / beginning_inventory,
    asking_1q = lead(asking_growth, 1),
    asking_4q = lead(asking_growth, 4),
    effective_1q = lead(effective_growth, 1),
    effective_4q = lead(effective_growth, 4)
  ) %>%
  ungroup()

# First quarter has no preceding inventory. Final quarters have no future outcome.
# Keeping all historical rows for descriptive analysis
data_1q <- housing %>% filter(!is.na(supply_rate), !is.na(asking_1q))
data_4q <- housing %>% filter(!is.na(supply_rate), !is.na(asking_4q))
nrow(data_1q)
nrow(data_4q)

### Descriptive statistics by market
market_summary <- housing %>%
  group_by(market) %>%
  summarise(
    total_deliveries = sum(deliveries),
    avg_supply = mean(supply_rate, na.rm = TRUE),
    avg_asking_growth = mean(asking_growth),
    avg_effective_growth = mean(effective_growth),
    avg_vacancy = mean(vacancy),
    avg_absorption = mean(absorption_rate, na.rm = TRUE),
    .groups = "drop"
  )
market_summary

### Historical trends (annual averages of quarterly measures by market)
# Average quarterly rates
# 2016 supply and absorption averages exclude Q1 (because of no beginning inventory)
annual_market <- housing %>%
  group_by(market, year) %>%
  summarise(
    supply_rate = mean(supply_rate, na.rm = TRUE),
    asking_growth = mean(asking_growth),
    vacancy = mean(vacancy),
    absorption_rate = mean(absorption_rate, na.rm = TRUE),
    .groups = "drop"
  )

plot_trends <- annual_market %>%
  select(market, year, supply_rate, asking_growth, vacancy) %>%
  pivot_longer(cols = c(supply_rate, asking_growth, vacancy),
               names_to = "measure", values_to = "rate") %>%
  mutate(measure = factor(measure,
    levels = c("supply_rate", "asking_growth", "vacancy"),
    labels = c("New supply (%)", "Asking rent growth (%)", "Vacancy (%)"))) %>%
  ggplot(aes(x = year, y = rate, color = market)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  facet_wrap(~ measure, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(2016, 2025, 2)) +
  labs(x = "Year", y = NULL, color = "Market",
       caption = "Source: CoStar (2016–2025). Annual averages of quarterly rates.") +
  theme_bw(base_size = 13) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
plot_trends

### Scatterplots of supply and subsequent asking rent growth
# Black line is the pooled simple linear regression
plot_scatter <- housing %>%
  select(market, supply_rate, asking_1q, asking_4q) %>%
  pivot_longer(cols = c(asking_1q, asking_4q),
               names_to = "horizon", values_to = "rent_growth") %>%
  filter(!is.na(supply_rate), !is.na(rent_growth)) %>%
  mutate(horizon = factor(horizon, levels = c("asking_1q", "asking_4q"),
                          labels = c("One quarter later", "Four quarters later"))) %>%
  ggplot(aes(x = supply_rate, y = rent_growth)) +
  geom_point(aes(color = market), alpha = 0.75) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(~ horizon) +
  labs(x = "New supply rate (%)", y = "Subsequent quarterly asking rent growth (%)",
       color = "Market", caption = "Source: CoStar, 2016–2025.") +
  theme_bw(base_size = 13) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
plot_scatter

### Simple regressions
simple_1q <- lm(asking_1q ~ supply_rate, data = data_1q)
simple_4q <- lm(asking_4q ~ supply_rate, data = data_4q)
summary(simple_1q)
summary(simple_4q)

### Multiple regressions (market and calendar-quarter controls)
# factor(period) distinguishes every year-quarter
controlled_1q <- lm(asking_1q ~ supply_rate + factor(market) + factor(period),
                    data = data_1q)
controlled_4q <- lm(asking_4q ~ supply_rate + factor(market) + factor(period),
                    data = data_4q)
summary(controlled_1q)
summary(controlled_4q)

### Effective rent growth comparison
simple_eff_1q <- lm(effective_1q ~ supply_rate, data = data_1q)
simple_eff_4q <- lm(effective_4q ~ supply_rate, data = data_4q)
controlled_eff_1q <- lm(effective_1q ~ supply_rate + factor(market) + factor(period),
                        data = data_1q)
controlled_eff_4q <- lm(effective_4q ~ supply_rate + factor(market) + factor(period),
                        data = data_4q)
summary(simple_eff_1q)
summary(simple_eff_4q)
summary(controlled_eff_1q)
summary(controlled_eff_4q)

### Exploratory model (accounts for contemporary market conditions)
# Absorption and vacancy may also respond to supply
demand_1q <- lm(asking_1q ~ supply_rate + factor(market) + factor(period) +
                  absorption_rate + vacancy, data = data_1q)
demand_4q <- lm(asking_4q ~ supply_rate + factor(market) + factor(period) +
                  absorption_rate + vacancy, data = data_4q)
summary(demand_1q)
summary(demand_4q)

### Plotting the supply coefficients and conventional 95% confidence intervals
results <- data.frame(
  horizon = rep(c("One quarter later", "Four quarters later"), each = 2),
  model = rep(c("Simple", "With controls"), 2),
  estimate = c(coef(simple_1q)["supply_rate"], coef(controlled_1q)["supply_rate"],
               coef(simple_4q)["supply_rate"], coef(controlled_4q)["supply_rate"]),
  lower = c(confint(simple_1q)["supply_rate", 1], confint(controlled_1q)["supply_rate", 1],
            confint(simple_4q)["supply_rate", 1], confint(controlled_4q)["supply_rate", 1]),
  upper = c(confint(simple_1q)["supply_rate", 2], confint(controlled_1q)["supply_rate", 2],
            confint(simple_4q)["supply_rate", 2], confint(controlled_4q)["supply_rate", 2])
)
results$horizon <- factor(results$horizon, levels = c("One quarter later", "Four quarters later"))
results

plot_coefficients <- ggplot(results, aes(x = horizon, y = estimate, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.12,
                position = position_dodge(width = 0.4)) +
  geom_point(size = 3, position = position_dodge(width = 0.4)) +
  labs(x = NULL, y = "Change in rent growth (percentage points)", color = "Model",
       caption = "Source: CoStar. Estimated association per 1 percentage-point increase in supply; 95% OLS intervals.") +
  theme_bw(base_size = 13) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
plot_coefficients

### Regression diagnostic plots
par(mfrow = c(2, 2))
plot(controlled_1q)
plot(controlled_4q)
par(mfrow = c(1, 1))