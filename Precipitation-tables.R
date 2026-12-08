#Step 6: Make avg precipitation plot
bind_rows(LA = LA, PHL = PHL, .id = "City") %>%
  mutate(month = format(as.Date(date), "%b")) %>%
  group_by(City, month) %>%
  summarise(mean_precip = mean(actual_precipitation, na.rm = TRUE)) %>%
  ggplot(aes(month, mean_precip, fill = City)) +
  geom_col(position = "dodge") + labs(x = "Month", y = "Average Precipitation (inches)", title = "Average precipitation in PHL vs LA")


#Step 7: Make record precipitation plot
bind_rows(LA = LA, PHL = PHL, .id = "City") %>%
  mutate(month = format(as.Date(date), "%b")) %>%
  group_by(City, month) %>%
  summarise(high_precip = max(actual_precipitation, na.rm = TRUE)) %>%
  ggplot(aes(month, high_precip, fill = City)) +
  geom_col(position = "dodge") + labs(x = "Month", y = "Record Precipitation (inches)", title = "Record precipitation in PHL vs LA")

#Make a graph to show monthly avg/actual/min/max precipitation.
monthly_precip <- bind_rows(LA = LA, Philly = PHL, .id = "City") %>%
  mutate(Month = factor(format(as.Date(date), "%b"), levels = month.abb)) %>%
  group_by(City, Month) %>%
  summarise(
    monthly_avg_precip = mean(actual_precipitation, na.rm = TRUE),
    monthly_max_precip = max(actual_precipitation, na.rm = TRUE),
    monthly_min_precip = min(actual_precipitation, na.rm = TRUE),
    monthly_total_precip = sum(actual_precipitation, na.rm = TRUE),
    .groups = "drop"
  )



