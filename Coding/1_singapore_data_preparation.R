
# Step 1: Import Singapore Climate Dataset

climate_data <- read.csv(
  file.choose(),
  stringsAsFactors = FALSE
)

# View the dataset
View(climate_data)

# Display the first 6 observations
head(climate_data)

# Check the structure of the dataset
str(climate_data)

# Check the number of rows and columns
dim(climate_data)


# Step 2: Check data quality

# Check missing values
colSums(is.na(climate_data))

# Check duplicate rows
sum(duplicated(climate_data))

# Check the date range
range(as.Date(climate_data$time, format = "%d/%m/%Y"))

# Check summary statistics
summary(climate_data)


# Step 3: Convert date column

climate_data$time <- as.Date(
  climate_data$time,
  format = "%d/%m/%Y"
)

# Check the date format
str(climate_data)

# Check the first 6 dates
head(climate_data$time)


# Step 4: Check continuous daily observations

expected_dates <- seq(
  from = min(climate_data$time),
  to = max(climate_data$time),
  by = "day"
)

# Count expected dates
length(expected_dates)

# Count actual dates
length(climate_data$time)

# Check whether all dates are present
all(climate_data$time %in% expected_dates)

# Identify missing dates
missing_dates <- setdiff(
  expected_dates,
  climate_data$time
)

length(missing_dates)


# Step 5: Explore climate variable distributions

# Temperature histogram
hist(climate_data$Temperature_K,
     main = "Distribution of Temperature",
     xlab = "Temperature (K)",
     col = "lightblue")

# Precipitation histogram
hist(climate_data$Precipitation,
     main = "Distribution of Precipitation",
     xlab = "Precipitation rate",
     col = "lightgreen")

# Wind speed histogram
hist(climate_data$WindSpeed,
     main = "Distribution of Wind Speed",
     xlab = "Wind speed (m/s)",
     col = "lightpink")


# Step 6: Check precipitation values

# Count zero precipitation observations
sum(climate_data$Precipitation == 0)

# Calculate percentage of zero observations
mean(climate_data$Precipitation == 0) * 100

# Check negative precipitation values
sum(climate_data$Precipitation < 0)


# Step 7: Examine positive precipitation values

positive_precipitation <- climate_data$Precipitation[
  climate_data$Precipitation > 0
]

summary(positive_precipitation)

length(positive_precipitation)

hist(positive_precipitation,
     main = "Distribution of Positive Precipitation",
     xlab = "Precipitation rate",
     col = "lightgreen")


# Step 8: Document climate variable definitions

# Temperature: Kelvin (K)
# Precipitation: Rain precipitation rate (kg m-2 s-1)
# Wind speed: metres per second (m/s)

# Check variable names
names(climate_data)

# Check variable types
str(climate_data)

# Check the original measurement ranges
summary(climate_data)


# Step 9: Save the cleaned data set

write.csv(
  climate_data,
  "Singapore_Daily_Climate_Cleaned.csv",
  row.names = FALSE
)

# Confirm that the file was saved
file.exists("Singapore_Daily_Climate_Cleaned.csv")




