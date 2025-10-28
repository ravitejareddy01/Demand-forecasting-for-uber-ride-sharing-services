install.packages("dplyr")
install.packages("ggplot2")
install.packages("lubridate")
install.packages("forecast")

library(dplyr)
library(ggplot2)
library(lubridate)
library(forecast)


uber_data <- read.csv("C:/Users/ravit/OneDrive/Desktop/excel datasets/UberDataset.csv", stringsAsFactors = FALSE)

# Check first few rows
head(uber_data)

# Check column names
colnames(uber_data)
# Convert START_DATE to datetime

uber_data$START_DATE <- mdy_hm(uber_data$START_DATE)  # mm/dd/yyyy HH:MM

# Extract time components
uber_data <- uber_data %>%
  mutate(
    Date = as.Date(START_DATE),
    Day = day(START_DATE),
    Month = month(START_DATE, label = TRUE),
    Year = year(START_DATE),
    Hour = hour(START_DATE),
    Weekday = wday(START_DATE, label = TRUE)
  )


ggplot(uber_data, aes(x = Hour)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Trips by Hour of Day", x = "Hour", y = "Number of Trips")


ggplot(uber_data, aes(x = Weekday)) +
  geom_bar(fill = "darkgreen") +
  labs(title = "Trips by Day of the Week", x = "Weekday", y = "Number of Trips")


daily_trips <- uber_data %>%
  group_by(Date) %>%
  summarise(Total_Trips = n())


ggplot(daily_trips, aes(x = Date, y = Total_Trips)) +
  geom_line(color = "tomato") +
  labs(title = "Total Daily Trips Over Time", x = "Date", y = "Number of Trips")


ggplot(uber_data, aes(x = CATEGORY)) +
  
  geom_bar(fill = "purple") +
  
  labs(title = "Trip Category Breakdown", x = "Category", y = "Total Trips")



ggplot(uber_data, aes(x = PURPOSE)) +
  
  geom_bar(fill = "orange") +
  
  labs(title = "Trip Purpose Distribution", x = "Purpose", y = "Total Trips") +
  
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



uber_data %>%
  group_by(PURPOSE) %>%
  summarise(Total_Miles = sum(MILES, na.rm = TRUE)) %>%
  ggplot(aes(x = reorder(PURPOSE, -Total_Miles), y = Total_Miles)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(title = "Total Miles by Trip Purpose", x = "Purpose", y = "Total Miles") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# daily_trips from your code already exists
# Convert to time series (assume daily frequency)
ts_data <- ts(daily_trips$Total_Trips, frequency = 7)
fit <- auto.arima(ts_data)
future <- forecast(fit, h = 14)  # 14 days into future
plot(future,
     main = "Forecast of Daily Uber Trips (Next 14 Days)",
     xlab = "Time",
     ylab = "Trip Count")





# Ensure Date is proper
daily_trips$Date <- as.Date(daily_trips$Date)

# Convert to time series
ts_data <- ts(daily_trips$Total_Trips, frequency = 7)

# Fit ARIMA model
library(forecast)
model <- auto.arima(ts_data)

# Forecast next 30 days
future <- forecast(model, h = 30)

# Create future dates
last_date <- max(daily_trips$Date, na.rm = TRUE)
future_dates <- seq(from = last_date + 1, by = "day", length.out = 30)

# Forecast dataframe
forecast_df <- data.frame(
  Date = future_dates,
  Predicted_Trips = as.numeric(future$mean),
  Lower = as.numeric(future$lower[,2]),  # 95% lower bound
  Upper = as.numeric(future$upper[,2])   # 95% upper bound
)

# Plot actual + forecast + confidence intervals
library(ggplot2)
p <- ggplot() +
  geom_line(data = daily_trips, aes(x = Date, y = Total_Trips), color = "blue") +
  geom_line(data = forecast_df, aes(x = Date, y = Predicted_Trips), linetype = "dashed", color = "red") +
  geom_ribbon(data = forecast_df, aes(x = Date, ymin = Lower, ymax = Upper), fill = "pink", alpha = 0.3) +
  labs(title = "Forecast of Uber Trips for Next 30 Days",
       x = "Date",
       y = "Trip Count") +
  theme_minimal()

print(p)   # Important if running inside a script
