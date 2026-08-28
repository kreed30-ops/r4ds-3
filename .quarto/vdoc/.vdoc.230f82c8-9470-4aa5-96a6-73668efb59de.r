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
score_2015 <- dbplyr_dist |>
    filter(year == 2015, !is.na(rla_score)) |>
    select(district_id, district_name, state, rla_2015 = rla_score)
score_2023 <- dbplyr_dist |>
    filter(year == 2023, !is.na(rla_score)) |>
    select(district_id, rla_2023 = rla_score)
score_change <- score_2015 |>
    inner_join(score_2023, by = "district_id") |>
    mutate(rla_change = rla_2023 - rla_2015) |>
    select(district_id, district_name, state, rla_change) |>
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
    mutate(rla_change = rla_2023 - rla_2015) |>
    select(stateabb, state_name, rla_change) |>
    arrange(rla_change) |>
    collect()
state_change
#
#
#
score_change |>
    mutate(change_direction = case_when(
        rla_change > 0 ~ "Positive",
        rla_change < 0 ~ "Negative",
        TRUE ~ "No change"
    )) |>
    ggplot(aes(x = rla_change, fill = change_direction)) +
    geom_histogram(bins = 30, color = "white") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "firebrick") +
    labs(
        title = "Distribution of District Reading-Score Changes",
        subtitle = paste(nrow(score_change), "districts with data in both 2015 and 2023"),
        x = "Reading-score change (2023 - 2015)",
        y = "Number of districts",
        fill = "Change direction",
        caption = "Source: Stanford Education Data Archive 2025"
    )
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
state_score_changes <- state_2015 |>
    inner_join(state_2023, by = "stateabb") |>
    mutate(
        rla_change = rla_2023 - rla_2015,
        change_direction = if_else(rla_change > 0, "Improvement", "Decline")
    ) |>
    collect() |>
    arrange(rla_2023) |>
    mutate(state_name = factor(state_name, levels = state_name))

ggplot(state_score_changes, aes(y = state_name)) +
    geom_segment(
        aes(x = rla_2015, xend = rla_2023, color = change_direction),
        arrow = arrow(length = unit(0.12, "inches")),
        linewidth = 0.8
    ) +
    geom_point(aes(x = rla_2015), color = "gray50", size = 2) +
    labs(
        title = "State Reading-Score Changes from 2015 to 2023",
        subtitle = "States are ordered by their 2023 reading score",
        x = "Reading score",
        y = NULL,
        color = "Direction of change",
        caption = "Source: Stanford Education Data Archive 2025"
    )
#
#
#
atus_database <- dbConnect(duckdb(), "data/atus.duckdb", read_only = TRUE)
dbplyr_act <- tbl(atus_database, "activities")
dbplyr_resp <- tbl(atus_database, "respondents")
dbplyr_codes <- tbl(atus_database, "activity_codes")
print(dbplyr_resp)
respondent_counts <- dbplyr_resp |>
    count(sex, employment_status, sort = TRUE) |>
    collect()
respondent_counts
respondent_year_counts <- dbplyr_resp |>
    count(year) |>
    collect() |>
    arrange(year)
respondent_year_counts
table_counts <- tibble(
    table_name = c("activities", "respondents", "activity_codes"),
    n_rows = c(
        dbplyr_act |> summarise(n_rows = n()) |> collect() |> pull(n_rows),
        dbplyr_resp |> summarise(n_rows = n()) |> collect() |> pull(n_rows),
        dbplyr_codes |> summarise(n_rows = n()) |> collect() |> pull(n_rows)
    )
)
table_counts
activity_category_counts <- dbplyr_act |>
    inner_join(tbl(atus_database, "activity_codes"), by = "activity_code") |>
    count(major_name, sort = TRUE) |>
    collect()
activity_category_counts
activity_category_duration <- dbplyr_act |>
    inner_join(tbl(atus_database, "activity_codes"), by = "activity_code") |>
    group_by(major_name) |>
    summarise(avg_duration_min = mean(duration_min, na.rm = TRUE)) |>
    arrange(desc(avg_duration_min)) |>
    collect()
activity_category_duration
weekday_non_labor_minutes <- dbplyr_resp |>
    filter(
        day_type == "Weekday",
        employment_status == "Not in labor force"
    ) |>
    inner_join(dbplyr_act, by = "tucaseid") |>
    inner_join(tbl(atus_database, "activity_codes"), by = "activity_code") |>
    select(tucaseid, sex, major_name, duration_min) |>
    group_by(tucaseid, sex, major_name) |>
    summarise(minutes = sum(duration_min, na.rm = TRUE)) |>
    collect()
weekday_non_labor_minutes
activity_avg <- weekday_non_labor_minutes |>
    group_by(sex, major_name) |>
    summarise(mean_weekday_minutes = mean(minutes)) |>
    arrange(sex, desc(mean_weekday_minutes))
activity_avg
dbplyr_codes <- dbplyr_codes |>
    collect()
dbplyr_codes
dbDisconnect(atus_database, shutdown = TRUE)
#
#
#
atus_database <- dbConnect(duckdb(), "data/atus.duckdb", read_only = TRUE)
dbplyr_act <- tbl(atus_database, "activities")
dbplyr_resp <- tbl(atus_database, "respondents")
dbplyr_codes <- tbl(atus_database, "activity_codes")
keep_cats <- c(
    "Personal Care Activities",
    "Household Activities",
    "Caring For & Helping Household (HH) Members",
    "Socializing, Relaxing, and Leisure"
)
hourly_avg <- dbplyr_act |>
    mutate(hour = start_hhmm %/% 100L) |>
    filter(hour >= 6L, hour <= 23L) |>
    left_join(dbplyr_codes |> select(activity_code, major_name),
        by = "activity_code") |>
    filter(major_name %in% keep_cats) |>
    inner_join(dbplyr_resp |>
        filter(str_starts(employment_status, "Not"),
            day_type == "Weekday") |>
        select(tucaseid, sex),
        by = "tucaseid") |>
    group_by(sex, hour, major_name) |>
    summarise(avg_min = mean(duration_min, na.rm = TRUE), .groups = "drop") |>
    collect()
hourly_avg
dbDisconnect(atus_database, shutdown = TRUE)
#
#
#
activity_avg |>
    filter(major_name != "Data Codes") |>
    mutate(major_name = fct_reorder(major_name, mean_weekday_minutes)) |>
    ggplot(aes(
        x = mean_weekday_minutes,
        y = major_name,
        fill = sex
    )) +
    geom_col(position = "dodge") +
    labs(
        title = "How Non-Employed Americans Spend Weekdays",
        subtitle = "Average daily minutes by major activity category and sex",
        x = "Average minutes per weekday",
        y = "Major activity category",
        fill = "Sex",
        caption = "Source: BLS American Time Use Survey (2003-2024). Weekday non-employed respondents."
    ) +
    theme_minimal()
#
#
#
ggplot(hourly_avg, aes(x = hour, y = avg_min, fill = major_name)) +
    geom_area(alpha = 0.85) +
    facet_wrap(~ sex) +
    scale_x_continuous(
        breaks = c(6, 9, 12, 15, 18, 21),
        labels = c("6 AM", "9 AM", "Noon", "3 PM", "6 PM", "9 PM")
    ) +
    labs(
        title = "Time Use by Hour of Day, Non-Employed Americans (Weekdays)",
        subtitle = "Average minutes in activities starting in each hour, by sex",
        x = NULL,
        y = "Average minutes in activities starting this hour",
        fill = "Activity",
        caption = "Source: BLS American Time Use Survey (2003-2024). Weekday non-employed respondents."
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
#
#
#
