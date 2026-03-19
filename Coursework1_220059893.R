#' ---
#' title: Time Series Coursework 1
#' author: Mosan Shahzad
#' date: 17/03/2026
#' ---

# Packages ------------------------------------------

library(prophet)
library(zoo)
library(ggplot2)

# Introducing The Project -------------------------------------------------

# Purpose: The purpose of this project is to conduct a time series analysis on
#          the AirPassenger dataset which looks at the number of passengers
#          travelling on international flights.
# Aim: We would like to better understand the data set and be able to make
#      meaningful predictions in regards to future forecasting
# Method: We will do this by exploring the trend and seasonal components of the
#         time series as well as applying Meta's Prophet forecasting system to
#         predict future number of passengers on international flights


# Introducing The AirPassenger Dataset ------------------------------------

data(AirPassengers)

# Creating a data frame
air_data <- data.frame(
    ds = as.Date(as.yearmon(time(AirPassengers))), # Extracts time index, converts to year-month format and then into a date object
    y = as.numeric(AirPassengers) # Produces the raw passenger data as numerics
)

head(AirPassengers)
str(AirPassengers)



# Exploratory Analysis  ---------------------------------------------------

# Plot the data
ggplot( air_data, aes( x = ds, y = y )) +
    geom_line() +
    labs(
        title = "Monthly Airline Passengers",
        x = "Year",
        y = "Passengers (thousands)"
    )


# Linear Trend Analysis ---------------------------------------------------

trend_model<-lm(y~ds, data = air_data)
summary(trend_model) # Write mathematically the Mt = Beta_0 + Beta_1 * x
ggplot( air_data, aes( x = ds, y = y )) +
    geom_line() +
    geom_smooth(method = "lm", se = FALSE) +
    labs(
        title = "Monthly Airline Passengers",
        x = "Year",
        y = "Passengers (thousands)"
    )


# Moving Average ----------------------------------------------------------



air_data$moving_average <- stats::filter(
    air_data$y,
    rep(1/12,12),
    sides = 1 # averages the past 11 points
)

ggplot(air_data, aes(x = ds)) +
    geom_line(aes(y = y), alpha = 0.5) +
    geom_line(aes(y = moving_average), colour = "red") +
    labs(
        title = "Passenger Numbers with 12-Month Moving Average",
        x = "Year",
        y = "Passengers (thousands)"
    )

# Prophet Model Forecasting -----------------------------------------------

prophet_model = prophet(air_data)

# create future dates
future_dates <- make_future_dataframe(
    prophet_model,
    periods = 120,
    freq = "month"
    )
prophet_forecast = predict(prophet_model,future_dates)
head(prophet_forecast)
plot(prophet_model,prophet_forecast)

# Trend and seasonal components
prophet_plot_components(prophet_model, prophet_forecast)
