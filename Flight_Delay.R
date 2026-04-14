library(readxl)
flight_delays <- read_excel("1657873325_flightdelays.xlsx")
View(flight_delays)

colSums(is.na(flight_delays))
flight_delays <- na.omit(flight_delays)

summary(flight_delays)

str(flight_delays) # str =

# Plot the histograms to understand the relationships between scheduled time, carrier, destination, origin, weather, and day of the week
library(plotly)
for (var in c("schedtime", "carrier", "dest", "origin", "weather", "dayweek")) {
  plot_ly(flight_delays, x = ~get(var), type = "histogram", nbinsx = 30) %>%
    layout(title = paste("Histogram of", var)) %>%
    print()
}

# Plot the scatter plot for flights on time and delayed
library(dplyr)

p <- plot_ly(data = flight_delays, x = ~schedtime, y = ~deptime, type = 'scatter', mode = 'markers',
             marker = list(color = 'red'), name = 'Scheduled Time')


# Set
p

# Plot the box plot to understand how many days in a month flights are delayed by what time
plot_ly(flight_delays, x = ~as.factor(daymonth), y = ~deptime, color = ~delay, type = "box") %>%
  layout(title = "Box plot for flight delays by day of the month")

# Define the hours of departure
# Extract the hour portion
flight_delays$deptime_char <- as.character(flight_delays$deptime)

flight_delays$hour_of_departure <- as.numeric(substr(flight_delays$deptime_char, start=1,
                                                     stop=nchar(flight_delays$deptime_char)-2))

# Create a categorical representation of data using a table
# View the data
View(flight_delays[, c("deptime", "hour_of_departure")])

contingency_table <- table(flight_delays$carrier, flight_delays$delay)

View(contingency_table)

delay_ratio <- contingency_table[, "delayed"] / contingency_table[, "ontime"]
delay_ratio

# Redefine the delay variables

flight_delays$delay <- ifelse(flight_delays$delay == "ontime", 0, 1)

# Understand the summary of major variables

major_variables <- c('schedtime', 'deptime', 'distance', 'weather', 'dayweek', 'daymonth', 'delay')
summary(flight_delays[, major_variables])

# Plot histograms of major variables
for (var in c('schedtime', 'deptime', 'distance', 'weather', 'dayweek', 'daymonth', 'delay')) {
  p <- plot_ly(flight_delays, x = ~get(var), type = "histogram", nbinsx = 30) %>%
    layout(title = paste("Histogram of", var))
  print(p)
}
p

# Plot a pie chart to see how many flights were delayed
# Calculate the distribution of delays
delay_counts <- table(flight_delays$delay)
# Create a pie chart using Plotly
plot_ly(labels = c('On Time', 'Delayed'), values = delay_counts, type = 'pie') %>%
  layout(title = "Distribution of Flight Delays")
