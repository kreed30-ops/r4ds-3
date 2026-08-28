#
#
#
#
#
#
#
#
#
#
#
#
#
#| message: false
library(tidyverse)
library(DBI)
library(duckdb)
library(dbplyr)
#
#
#
database <- dbConnect(duckdb(), "data/seda_2025.duckdb", read_only = TRUE)
dbplyr_dist <- tbl(database, "district_scores")
#
#
#
#| cache: true
#| cache.extra: !expr file.mtime("data/seda_2025.duckdb")
score_2015 <- dbplyr_dist |>
    filter(year == 2015, !is.na(rla_score)) |>
    select(district_id, district_name, state, rla_2015 = rla_score)
score_2023 <- dbplyr_dist |>
    filter(year == 2023, !is.na(rla_score)) |>
    select(district_id, rla_2023 = rla_score)
score_change <- score_2015 |>
    inner_join(score_2023, by = "district_id") |>
    mutate(score_change = rla_2023 - rla_2015) |>
    select(district_id, district_name, state, score_change) |>
    collect()
score_change
state_2015 <- tbl(database, "state_scores") |>
    filter(year == 2015, !is.na(rla_score)) |>
    select(stateabb, state_name, rla_2015 = rla_score)
state_2023 <- tbl(database, "state_scores") |>
    filter(year == 2023, !is.na(rla_score)) |>
    select(stateabb, rla_2023 = rla_score)
state_change <- state_2015 |>
    inner_join(state_2023, by = "stateabb") |>
    mutate(state_change = rla_2023 - rla_2015) |>
    select(stateabb, state_name, state_change) |>
    collect()
state_change
#
#
#
district_scores_2023 <- dbplyr_dist |>
    filter(year == 2023, !is.na(rla_score)) |>
    collect()

ggplot(district_scores_2023, aes(x = rla_score)) +
    geom_histogram(bins = 30, color = "white", fill = "steelblue") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "firebrick") +
    labs(
        title = "Distribution of District Reading Scores in 2023",
        subtitle = paste(nrow(district_scores_2023), "districts with non-missing scores"),
        x = "Reading score",
        y = "Number of districts",
        caption = "Source: Stanford Education Data Archive 2025"
    )
#
#
#
