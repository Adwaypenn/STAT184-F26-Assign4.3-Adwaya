library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)

# Load data 
ranks_raw <- read_csv("ArmedForcesRanks.csv")

# Ordering the ranks, lowest to highest
rank_order <- ranks_raw %>%
  arrange(factor(str_sub(Pay.Grade, 1, 1), levels = c("E", "W", "O")),
          parse_number(Pay.Grade)) %>%
  distinct(Rank) %>%
  pull(Rank)

# Make each row one soldier
soldiers <- ranks_raw %>%
  uncount(Frequency) %>%
  mutate(Rank = factor(Rank, levels = rank_order))

# Build and format one table for a given sex
make_table <- function(sex_label) {
  soldiers %>%
    filter(Sex == sex_label) %>%
    tabyl(Rank, Branch) %>%
    adorn_totals(c("row", "col")) %>%
    adorn_percentages("all") %>%
    adorn_pct_formatting(digits = 1) %>%
    adorn_ns(position = "front",
             format_func = function(x) format(x, big.mark = ",")) %>%
    kable(caption = paste0("Active Duty ", sex_label,
                           " by Rank and Branch. Cells show count (relative frequency = cell / total ",
                           tolower(sex_label), "). Source: DMDC, June 2024.")) %>%
    kable_styling(bootstrap_options = "striped", full_width = FALSE)
}

make_table("Male")
make_table("Female")