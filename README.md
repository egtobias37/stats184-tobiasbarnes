# stats184-tobiasbarnes
Group Member: Emma Tobias
Group Member: Maggie Barnes

#Question: How does monthly average temperature and precipitation compare in LA and Philly?

#Step 1: Get PHL and LA weather data.
library(tidyverse)
library(dplyr)
library(rvest)

#PHL and LA tables came from Kaggle US Weather History data set. They are public domain and you download the csv file and upload to R.
# https://www.kaggle.com/datasets/thedevastator/us-weather-history-12-months-of-record-setting-t?select=KPHL.csv

PHL <- read.csv("data/raw/KPHL (1).csv")
<<<<<<< HEAD
LA <- read.csv("date/raw/KCQT.csv")
=======
LA <- read.csv("KCQT.csv")
>>>>>>> a26b8fe805084728cd302c5784c354c8c7cb9f45

#Step 2: Make average temperature graph.
ggplot(PHL, aes(x = actual_mean_temp)) +
geom_bar() +
labs(title = "Average Temperature in Philly", x = "Average Temperature for Day", y = "Number of Days")

ggplot(LA, aes(x = actual_mean_temp)) +
geom_bar() +
labs(title = "Average Temperature in LA", x = "Average Temperature for a Day", y = "Number of Days")

#Step 3: Combined the data sets and make two graphs.
combined <- bind_rows(mutate(PHL, City = "Philly"), mutate(LA, City = "LA"))

ggplot(combined, aes(x = actual_mean_temp, fill = City)) +
geom_bar() +
labs(title = "Comparsion of Average Temperature in LA and Philly", x = "Average Temperature for a Day", y = "Number of Days")

ggplot(combined, aes(x = factor(date), y- actual_mean_temp, fill = City)) +
geom_col(position = "dodge", width = 0.7) +
labs(title = "Comparsion of Average Temperature in LA and Philly", x = "Date", y = "Average Temperature")

<<<<<<< HEAD
#Step 4: Summarize the date by monthly average temperature, max temperature and min temperature.
=======
#Step 4: Summarise the date by monthly average temperature, max temperature and min temperature.
>>>>>>> a26b8fe805084728cd302c5784c354c8c7cb9f45
monthly <- combined %>%
mutate(date = as.Date(date), Month = month(date, label = TRUE, abbr = TRUE)) %>%
group_by(City, Month) %>%
summarise(monthly_avg_temp = mean(actual_mean_temp, na.rm = TRUE), .groups = "drop")

ggplot(monthly, aes(x = Month, y = monthly_avg_temp, fill = City)) +
geom_col(position = "dodge", width = 0.7) +
labs(title = "Monthly Average Temperature: Philly vs LA", x = "Month", y = "Average Temperature (°F)")

monthly_min <- combined %>%
mutate(date = as.Date(date), Month = month(date, label = TRUE)) %>%
group_by(City, Month) %>%
summarise(monthly_avg_min = mean(actual_min_temp, na.rm = TRUE), .groups = "drop")

monthly_max <- combined %>%
mutate(date = as.Date(date), Month = month(date, label = TRUE)) %>%
group_by(City, Month) %>%
summarise(monthly_avg_max = mean(actual_max_temp, na.rm = TRUE), .groups = "drop")

monthly_temps <- monthly %>%
left_join(monthly_max, by = c("City", "Month"))

monthly_temps <- monthly_temps %>%
left_join(mothly_min, by = c("City", "Month"))

<<<<<<< HEAD
#Step 5: Make a graph for Max and Min temperatures. 
=======
#Step 5: Make a graph for 
>>>>>>> a26b8fe805084728cd302c5784c354c8c7cb9f45
graph_table <- monthly_temps %>%
pivot_longer(cols = c(monthly_avg_max, monthly_avg_min), names_to = "temp_type", values_to = "temperature")

ggplot(graph_table, aes(x = Month, y = temperature, color = City, linetype = temp_type, group = interaction(City, temp_type))) +
geom_line(linewidth = 1) +
geom_point() +
labs(title = "Comparison of Average Monthly Max and Min Temperatures in LA and Philly", x = "Month", y = "Temperature", color = "City", linetype = "Temperature Type")
<<<<<<< HEAD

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
<<<<<<< HEAD
=======
>>>>>>> a26b8fe805084728cd302c5784c354c8c7cb9f45
=======

#Step 8: Perform a t-test to find the average annual temperature and precipitation in LA and Philly. 
t.test(monthly_avg_temp ~ City, data = monthly_temps)
t.test(monthly_avg_precip ~ City, data = monthly_precip)
>>>>>>> ac0215f57966cdcdc2efa475a1a053884fb9f3f4
