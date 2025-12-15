
# Hospital Bed Occupancy Forecasting Project

# Install packages
install.packages(c("ggplot2", "forecast", "prophet", "dplyr", "lubridate"))

#Load the libraries
library(ggplot2)
library(forecast)
library(prophet)
library(dplyr)
library(lubridate)

#  Load data and since there is no dataset i simulated the dataset over 1 year
if (!file.exists("hospital_bed_data.csv")) {
  set.seed(123)
  date <- seq.Date(from = as.Date("2024-01-01"), by = "day", length.out = 365)
  beds_occupied <- round(runif(365, min = 50, max = 100))
  hospital_data <- data.frame(date, beds_occupied)
} else {
  hospital_data <- read.csv("hospital_bed_data.csv")
  hospital_data$date <- as.Date(hospital_data$date, format="%Y-%m-%d")
}

#Explore the data
head(hospital_data)
summary(hospital_data)
str(hospital_data)

# Plot occupancy over time
ggplot(hospital_data, aes(x = date, y = beds_occupied)) +
  geom_line(color = "steelblue") +
  labs(title = "Hospital Bed Occupancy Over Time",
       x = "Date", y = "Beds Occupied")


#  Forecast using ARIMA
ts_data <- ts(hospital_data$beds_occupied, frequency = 7) # weekly seasonality
fit_arima <- auto.arima(ts_data)
forecast_arima <- forecast(fit_arima, h = 30)
plot(forecast_arima)

# Forecast using Prophet
prophet_data <- hospital_data %>%
  rename(ds = date, y = beds_occupied)

m <- prophet(prophet_data)
future <- make_future_dataframe(m, periods = 30)
forecast_prophet <- predict(m, future)

# Plot Prophet forecast
plot(m, forecast_prophet)
prophet_plot_components(m, forecast_prophet)

#  Save forecasted data for Power BI
forecast_to_save <- forecast_prophet %>%
  select(ds, yhat, yhat_lower, yhat_upper)

write.csv(forecast_to_save, "hospital_bed_forecast.csv", row.names = FALSE)

# Save data for Power BI
write.csv(hospital_data, "hospital_bed_actual.csv", row.names = FALSE)


