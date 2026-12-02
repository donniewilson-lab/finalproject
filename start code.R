library(tidyverse)
library(readxl)
library(sf)
library(tidycensus)
library(ggplot2)


######load census data######
years <- c(2010, 2015, 2019, 2025)


#states used: 
#massachesetts (ed), 
#california (econ size), 
#texas (econ momentum), 
#florida, (tourism) 
#nc (ref)


######clean data, isolate relevant columns######

######average state income for each state######

#state_income <- get_acs(geography = 'state',
                        #variables = 'B19013_001',
                       # year = c(2010, 2015, 2019, 2025),
                      #  survey = 'acs1')


state_income_all <- map_dfr(years, ~ get_acs(
  geography = "state",
  variables = "B19013_001",
  year = .x,
  survey = "acs1"
), .id = "year_index")

state_income_all <- state_income_all |> 
  rename(estimated_income = estimate) 
  
state_income_all <- state_income_all |> 
  rename(income_moe = moe)

######poverty rate for each state######

#state_poverty <- get_acs(geography = 'state',
  #                       variables = c(poverty_rate = 'S1701_C03_001'),
  #                       year = 2010,
   #                      survey = 'acs1')


state_poverty_all <- map_dfr(years, ~ get_acs(
  geography = "state",
  variables = c(poverty_rate = 'S1701_C03_001'),
  year = .x,
  survey = "acs1"
), .id = "year_index")

state_poverty_all <- state_poverty_all |> 
  rename(estimated_poverty_rate = estimate)

state_poverty_all <- state_poverty_all |> 
  rename(poverty_moe = moe)

######compare income and poverty######

total_data <- full_join(state_income_all, state_poverty_all, by = c('year_index', 'NAME'))

scale_factor <- max(total_data$estimated_income) / max(total_data$estimated_poverty_rate)

total_data <- total_data |> 
  mutate(pr_scaled = estimated_poverty_rate*scale_factor)

focus_states_only <- total_data |> 
  filter(NAME %in% c('Massachusetts', 
                     'California', 
                     'Texas', 
                     'Florida', 
                     'North Carolina'))



##poverty population##

state_poverty <- map_dfr(years, ~ get_acs(
  geography = "state",
  variables = c(poverty_pct = "DP03_0119PE"),
  year = .x, 
  survey = "acs1"
), .id = "year_index")

focus_only_state_poverty <- state_poverty |> 
  filter(NAME %in% c('Massachusetts', 
                     'California', 
                     'Texas', 
                     'Florida', 
                     'North Carolina'))




total_divided <- split(focus_states_only, focus_states_only$year_index)


total_2010 <- total_divided[[1]]

total_2010_long <- pivot_longer(total_2010,
                                cols = c(estimated_income, pr_scaled),
                                names_to = 'variable',
                                values_to = 'value')



total_2015 <- total_divided[[2]]

total_2015_long <- pivot_longer(total_2015,
                                cols = c(estimated_income, pr_scaled),
                                names_to = 'variable',
                                values_to = 'value')



total_2020ish <- total_divided[[3]]

total_2020_long <- pivot_longer(total_2020ish,
                                cols = c(estimated_income, pr_scaled),
                                names_to = 'variable',
                                values_to = 'value')



total_2025 <- total_divided[[4]]

total_2025_long <- pivot_longer(total_2025,
                                cols = c(estimated_income, pr_scaled),
                                names_to = 'variable',
                                values_to = 'value')


total_long <- pivot_longer(focus_states_only,
                           cols = c(estimated_income, pr_scaled),
                           names_to = 'variable',
                           values_to = 'value')

######visuals######

ggplot(total_long, aes(x = year_index, y = value, color = variable)) +
  geom_line(linewidth = 1)


ggplot(total_2010_long, aes(x = NAME, y = value, fill = variable)) +
  geom_col(position = "dodge")


ggplot(total_2015_long, aes(x = NAME, y = value, fill = variable)) +
  geom_col(position = "dodge")


ggplot(total_2020_long, aes(x = NAME, y = value, fill = variable)) +
  geom_col(position = "dodge")


ggplot(total_2025_long, aes(x = NAME, y = value, fill = variable)) +
  geom_col(position = "dodge")


options(scipen = 999)

#income_only 
ggplot(focus_states_only, aes(x = year_index, y = estimated_income, group = NAME, color = NAME)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_discrete(limits = c('1', '2', '3', '4'),
                   labels = c('1'='2010', '2'='2015', '3'='2019', '4'='2025')) +
  labs(x = 'Year',
       y = 'Average State Income (USD)',
       title = 'Average Yearly Income by State',
       color = 'State') +
  theme_minimal()
  
  
#pr_only (unscaled)
ggplot(focus_states_only, aes(x = year_index, y = estimated_poverty_rate, group = NAME, color = NAME)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_discrete(limits = c('1', '2', '3', '4'),
                   labels = c('1'='2010', '2'='2015', '3'='2019', '4'='2025')) +
  labs(x = 'Year',
       y = 'State Poverty Rate (%)',
       title = 'Yearly Poverty Rate by State',
       color = 'State') +
  theme_minimal()


#comparison
ggplot(focus_states_only, aes(x = year_index)) +
  geom_line(aes(y = estimated_income, group = NAME, color = NAME, linetype = 'Income (USD)')) +
  geom_line(aes(y = pr_scaled, group = NAME, color = NAME, linetype = 'Poverty Rate (% Rescaled)')) +
  scale_x_discrete(limits = c('1', '2', '3', '4'),
                   labels = c('1'='2010', '2'='2015', '3'='2019', '4'='2025')) +
  labs(x = 'Year',
       y = NULL,
       title = 'Average Income vs. Poverty Rate (Scaled)',
       color = 'State',
       linetype = 'Variable') +
  theme_minimal()


#pop in poverty over time
ggplot(focus_only_state_poverty, aes(x = year_index, y = estimate, group = NAME, color = NAME)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_discrete(limits = c('1', '2', '3', '4'),
                   labels = c('1'='2010', '2'='2015', '3'='2019', '4'='2025')) +
  labs(x = 'Year',
       y = 'Population in Poverty (%)',
       title = 'Yearly Poverty Population by State',
       color = 'State') +
  theme_minimal()

######regression analysis######

income_is_dependent <- lm(estimated_income ~ estimated_poverty_rate, data = focus_states_only)


pr_is_dependent <- lm(estimated_poverty_rate ~ estimated_income, data = focus_states_only)


summary(income_is_dependent)
summary(pr_is_dependent)

print(summary(pr_is_dependent))
