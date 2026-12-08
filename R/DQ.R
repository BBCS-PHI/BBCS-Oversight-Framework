missing_columns <- metricengineR::check_missing_values(
  df = output$result$combined_calc_dfs,
  cols = c(
    "indicator_id",
    "start_date",
    "end_date",
    "time_period_type",
    "combination_id",
    "source_code"
  )
)

missing_columns |>
  dplyr::mutate(
    derived_time_period_type = metricengineR::derive_time_period_type(
      start_date = .data$start_date,
      end_date = .data$end_date
    )
  ) |>
  filter(is.na(derived_time_period_type), indicator_id == 182) |> 
  distinct(indicator_id, start_date, end_date) |> 
  View()


duplicates <- metricengineR::check_duplicates(
  df = output$result$combined_calc_dfs,
  key_cols = c("indicator_id", "start_date", "end_date", "aggregation_id",
               "age_group_code", "sex_code", "ethnicity_code", "imd_code", "value_type_code",
               "source_code")
)
