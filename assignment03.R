library(tidycensus)
library(tigris)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)
library(scales)

options(tigris_use_cache = TRUE)

state_abbr <- "TX"
geo_level <- "county"
year_acs <- 2024
survey <- "acs5"

my_vars <- c(
  owner = "B25003_002",
  tenure_total = "B25003_001",
  home_value = "B25077_001"
)

acs_wide <- get_acs(
  geography = geo_level,
  variables = my_vars,
  state = state_abbr,
  year = year_acs,
  survey = survey,
  geometry = TRUE,
  output = "wide"
)

glimpse(acs_wide) 

acs_wide <- acs_wide |>
  mutate(
    homeownership_rate = ownerE / tenure_totalE,
    homeownership_moe = moe_prop(
      ownerE,
      tenure_totalE,
      ownerM,
      tenure_totalM
    )
  )
acs_wide |>
  st_drop_geometry() |>
  select(NAME, homeownership_rate, homeownership_moe) |>
  slice_head(n = 10)

ggplot(acs_wide) +
  geom_sf(
    aes(fill = home_valueE),
    color = "white",
    linewidth = 0.1
  ) +
  scale_fill_viridis_c(
    name = "Median home value",
    labels = scales::dollar
  ) +
  labs(
    title = "Median Home Value by County in Texas",
    subtitle = "ACS 2024 5-Year Estimates",
    caption = "Source: U.S. Census Bureau, American Community Survey via tidycensus"
  ) +
  theme_void()

top10 <- acs_wide |>
  st_drop_geometry() |>
  arrange(desc(homeownership_rate)) |>
  transmute(
    Group = "Highest 10",
    County = NAME,
    `Homeownership rate (%)` = round(homeownership_rate * 100, 1),
    `MOE (%)` = round(homeownership_moe * 100, 1)
  ) |>
  slice_head(n = 10)

bottom10 <- acs_wide |>
  st_drop_geometry() |>
  arrange(homeownership_rate) |>
  transmute(
    Group = "Lowest 10",
    County = NAME,
    `Homeownership rate (%)` = round(homeownership_rate * 100, 1),
    `MOE (%)` = round(homeownership_moe * 100, 1)
  ) |>
  slice_head(n = 10)

homeownership_table <- bind_rows(top10, bottom10)

homeownership_table

knitr::kable(
  homeownership_table,
  caption = "Texas Counties with the Highest and Lowest Homeownership Rates"
)
