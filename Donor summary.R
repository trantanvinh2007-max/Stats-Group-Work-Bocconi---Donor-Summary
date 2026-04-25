library(readxl)
library(dplyr)
library(tidyr)

df_long <- read_excel("C:/Users/Admin/Downloads/my_data.xlsx")

df_long <- df_long %>%
  mutate(
    region = as.character(region),
    country = as.character(country),
    reportyear = as.integer(reportyear),
    population = as.numeric(population),
    metric = as.character(metric),
    value = as.numeric(value)
  )

df_wide <- df_long %>%
  pivot_wider(
    names_from = metric,
    values_from = value
  )

dcd_share_tbl <- df_wide %>%
  filter(!is.na(actual_dcd), !is.na(total_actual_dd), total_actual_dd > 0) %>%
  group_by(region) %>%
  summarise(
    dcd_share = sum(actual_dcd, na.rm = TRUE) / sum(total_actual_dd, na.rm = TRUE),
    .groups = "drop"
  )

dbd_util_tbl <- df_wide %>%
  filter(!is.na(actual_dbd), !is.na(utilized_dbd), actual_dbd > 0) %>%
  group_by(region) %>%
  summarise(
    dbd_util_rate = sum(utilized_dbd, na.rm = TRUE) / sum(actual_dbd, na.rm = TRUE),
    .groups = "drop"
  )

dcd_util_tbl <- df_wide %>%
  filter(!is.na(actual_dcd), !is.na(utilized_dcd), actual_dcd > 0) %>%
  group_by(region) %>%
  summarise(
    dcd_util_rate = sum(utilized_dcd, na.rm = TRUE) / sum(actual_dcd, na.rm = TRUE),
    .groups = "drop"
  )

donor_summary <- dcd_share_tbl %>%
  left_join(dbd_util_tbl, by = "region") %>%
  left_join(dcd_util_tbl, by = "region")

print(donor_summary)