############################################################
# PFDA – CLEANING / PRE-PROCESSING / VALIDATION
############################################################
## import Libraries
library(dplyr)
library(ggplot2)
library(stringr)
library(scales)        # for percent axis labels
library(formattable)
library(emmeans)
library(tidyr)
library(RColorBrewer)
library(gridExtra)

#create relative path
getwd()
setwd("C://Users//Angel//Documents//Angelina Liew Jia Xin//APU//Degree//Year 2//Semester 1//Programming For Data Analysis//Group//2 Dataset (1)")


## Dataset Import
flights  <- read.csv("flights.csv")
airlines <- read.csv("iata_airline_codes.csv")
airports <- read.csv("iata_airport_codes.csv")


#Initial previews 
head(flights); str(flights)

## DATA CLEANING

# Remove duplicates
flights <- distinct(flights)

# Keep cancelled/diverted flights but flag them
flights <- flights %>%
  mutate(CANCELLED_FLAG = CANCELLED,
         DIVERTED_FLAG = DIVERTED)

# Handle missing ARRIVAL_DELAY and AIRLINE_DELAY
flights <- flights %>%
  mutate(
    ARRIVAL_DELAY = ifelse(is.na(ARRIVAL_DELAY), 0, ARRIVAL_DELAY),
    AIRLINE_DELAY = ifelse(is.na(AIRLINE_DELAY), 0, AIRLINE_DELAY)
  )

# Treat NA delays as 0 for all delay types
delay_cols <- c("WEATHER_DELAY","AIR_SYSTEM_DELAY",
                "LATE_AIRCRAFT_DELAY","SECURITY_DELAY","NAS_DELAY")

flights <- flights %>%
  mutate(across(any_of(delay_cols), ~ replace_na(., 0)))

# Keep valid numeric ranges
flights <- filter(
  flights,
  AIRLINE_DELAY >= 0,
  ARRIVAL_DELAY <= 1000,
  DEPARTURE_DELAY <= 1000
)

# Reference for month/day ranges 
if ("MONTH" %in% names(flights))  flights <- filter(flights, MONTH  >= 1, MONTH  <= 12)
if ("DAY"   %in% names(flights))  flights <- filter(flights, DAY    >= 1, DAY    <= 31)

##  DATA PRE-PROCESSING 

# Factors (categoricals)
flights$AIRLINE             <- factor(flights$AIRLINE)
flights$ORIGIN_AIRPORT      <- factor(flights$ORIGIN_AIRPORT)
flights$DESTINATION_AIRPORT <- factor(flights$DESTINATION_AIRPORT)

# Enrich with airline names
flights <- dplyr::left_join(
  flights,
  airlines,
  by = c("AIRLINE" = "IATA_CODE"),
  suffix = c("_CODE", "_NAME")   # <- forces: AIRLINE_CODE (from flights), AIRLINE_NAME (from airlines)
)

# Enrich / validate airport codes (left-join names)
airports_trim <- airports |> select(IATA_CODE, AIRPORT, CITY, STATE, COUNTRY, LATITUDE, LONGITUDE)
flights <- flights |>
  left_join(airports_trim, by = c("ORIGIN_AIRPORT" = "IATA_CODE")) |>
  rename(ORIGIN_AIRPORT_NAME = AIRPORT, ORIGIN_CITY = CITY, ORIGIN_STATE = STATE,
         ORIGIN_COUNTRY = COUNTRY, ORIGIN_LAT = LATITUDE, ORIGIN_LON = LONGITUDE) |>
  left_join(airports_trim, by = c("DESTINATION_AIRPORT" = "IATA_CODE")) |>
  rename(DEST_AIRPORT_NAME = AIRPORT, DEST_CITY = CITY, DEST_STATE = STATE,
         DEST_COUNTRY = COUNTRY, DEST_LAT = LATITUDE, DEST_LON = LONGITUDE)

#  Month labels (for seasonal/visual analysis)
if ("MONTH" %in% names(flights)) {
  flights$MONTH_New <- factor(
    flights$MONTH,
    levels = 1:12,
    labels = c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
  )
}

# Create arrival-based delay bands
flights <- flights |>
  mutate(DELAY_CATEGORY = case_when(
    ARRIVAL_DELAY <= 0 ~ "On-time/Early",
    ARRIVAL_DELAY > 0 & ARRIVAL_DELAY <= 30   ~ "Minor Delay",
    ARRIVAL_DELAY > 30 & ARRIVAL_DELAY <= 120 ~ "Moderate Delay",
    ARRIVAL_DELAY > 120 ~ "Severe Delay",
    TRUE ~ NA_character_
  ))

#  Create weather-based delay type
if ("WEATHER_DELAY" %in% names(flights)) {
  flights <- flights |>
    mutate(WEATHER_CATEGORY = case_when(
      WEATHER_DELAY == 0 ~ "No Weather Delay",
      WEATHER_DELAY > 0  & WEATHER_DELAY <= 60  ~ "Minor Weather Delay",
      WEATHER_DELAY > 60 & WEATHER_DELAY <= 180 ~ "Moderate Weather Delay",
      WEATHER_DELAY > 180 ~ "Severe Weather Delay",
      TRUE ~ NA_character_
    ),
    WEATHER_CATEGORY = factor(
      WEATHER_CATEGORY,
      levels = c("No Weather Delay","Minor Weather Delay","Moderate Weather Delay","Severe Weather Delay")
    ))
}

# Build a regression-ready subset
regression_cols <- c("ARRIVAL_DELAY","AIRLINE_DELAY","WEATHER_DELAY",
                     "AIR_SYSTEM_DELAY","LATE_AIRCRAFT_DELAY",
                     "DEPARTURE_DELAY","DISTANCE","MONTH","MONTH_New",
                     "AIRLINE_NAME","AIRLINE_CODE","ORIGIN_AIRPORT","DESTINATION_AIRPORT")
regression_cols <- regression_cols[regression_cols %in% names(flights)]
flights_reg <- flights[, regression_cols, drop = FALSE]

##  DATA VALIDATION 

#  Missing values overview AFTER cleaning
colSums(is.na(flights))

# Ranges & distributions 
if ("MONTH" %in% names(flights))              print(range(flights$MONTH, na.rm = TRUE))
if ("ARRIVAL_DELAY" %in% names(flights))      print(summary(flights$ARRIVAL_DELAY))
if ("WEATHER_DELAY" %in% names(flights))      print(summary(flights$WEATHER_DELAY))
if ("AIR_SYSTEM_DELAY" %in% names(flights))   print(summary(flights$AIR_SYSTEM_DELAY))
if ("LATE_AIRCRAFT_DELAY" %in% names(flights))print(summary(flights$LATE_AIRCRAFT_DELAY))
if ("AIRLINE_DELAY" %in% names(flights))      print(summary(flights$AIRLINE_DELAY))

# Frequency checks
if ("DELAY_CATEGORY" %in% names(flights))   print(table(flights$DELAY_CATEGORY))
if ("WEATHER_CATEGORY" %in% names(flights)) print(table(flights$WEATHER_CATEGORY))
if ("MONTH_New" %in% names(flights))        print(table(flights$MONTH_New))

# Component consistency check (sum of causes vs ARRIVAL_DELAY)
comp_names <- intersect(c("AIRLINE_DELAY","WEATHER_DELAY","AIR_SYSTEM_DELAY",
                          "LATE_AIRCRAFT_DELAY","SECURITY_DELAY"), names(flights))

if (length(comp_names) > 0) {
  flights <- flights |>
    dplyr::mutate(
      COMPONENT_SUM = rowSums(pick(dplyr::all_of(comp_names)), na.rm = TRUE),
      COMP_MINUS_ARR = COMPONENT_SUM - ARRIVAL_DELAY
    )
}

#  Airport code validation (unmatched counts)
origin_unmatched <- sum(is.na(flights$ORIGIN_AIRPORT_NAME))
dest_unmatched   <- sum(is.na(flights$DESTINATION_AIRPORT_NAME))
cat("Unmatched ORIGIN_AIRPORT codes: ", origin_unmatched, "\n")
cat("Unmatched DESTINATION_AIRPORT codes: ", dest_unmatched, "\n")

## SAVE CLEANED DATA
write.csv(flights,     "flights_cleaned1_group.csv", row.names = FALSE)
write.csv(flights_reg, "flights_regression1_ready.csv", row.names = FALSE)

## Quick summaries for the report -----------------------------
by_airline <- flights |>
  group_by(AIRLINE_NAME) |>
  summarise(
    Total_Flights      = n(),
    Avg_Arrival_Delay  = mean(ARRIVAL_DELAY, na.rm = TRUE),
    Avg_Airline_Delay  = mean(AIRLINE_DELAY, na.rm = TRUE),
    Avg_Weather_Delay  = if ("WEATHER_DELAY" %in% names(flights)) mean(WEATHER_DELAY, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  ) |>
  arrange(desc(Total_Flights))
print(head(by_airline, 10))
write.csv(by_airline, "by_airline_summary.csv", row.names = FALSE)

# Before cleaning
nrow_raw <- nrow(read.csv("flights.csv"))

# After cleaning
nrow_clean <- nrow(flights)

cat("Rows before cleaning:", nrow_raw, "\n")
cat("Rows after cleaning: ", nrow_clean, "\n")

#To view summary of cleaned data
summary(flights)

############################################################################################################################################
# Objective 1 by Rohan A/L Saravanan TP076309 
# To analyse the relationship between weather delays and flight arrival delays across different months which affects the weather patterns. 
############################################################################################################################################

# Analysis 1-1: What are the typical and average delays of weather and arrival delays across months?
summary(flights[, c("WEATHER_DELAY", "ARRIVAL_DELAY")])
mean(flights$WEATHER_DELAY, na.rm=TRUE)
median(flights$WEATHER_DELAY, na.rm= TRUE)
mean(flights$ARRIVAL_DELAY,  na.rm = TRUE)
median(flights$ARRIVAL_DELAY, na.rm = TRUE)

summary_by_month <- flights %>%
  group_by(MONTH_New) %>%
  summarise(
    avg_weather    = mean(WEATHER_DELAY,  na.rm = TRUE),
    median_weather = median(WEATHER_DELAY, na.rm = TRUE),
    avg_arrival    = mean(ARRIVAL_DELAY,  na.rm = TRUE),
    median_arrival = median(ARRIVAL_DELAY, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )
summary_by_month

# Bar chart
ggplot(summary_by_month, aes(x = MONTH_New, y = avg_weather)) +
  geom_col(fill = "blue") +
  labs(title = "Average Weather Delay by Month",
       x= "Month", y = "Average Weather Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(summary_by_month, aes(x = MONTH_New, y = avg_arrival)) +
  geom_col(fill = "yellow") +
  labs(title = "Average Arrival Delay by Month",
       x = "Month", y = "Average Arrival Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Analysis 1-2: How different are weather delay types like Early, On-Time, Moderate, Severe across months?
stopifnot(all(c("WEATHER_CATEGORY","MONTH_New") %in% names(flights)))

prop_weather_by_month <- flights %>%
  filter(!is.na(MONTH_New), !is.na(WEATHER_CATEGORY)) %>%
  count(MONTH_New, WEATHER_CATEGORY, name = "n") %>%
  group_by(MONTH_New) %>%
  mutate(prop = n / sum(n),
         percentage = round(prop * 100, 2)) %>%
  ungroup()
prop_weather_by_month

#stack bar
ggplot(prop_weather_by_month,
       aes(x = MONTH_New, y = prop, fill = WEATHER_CATEGORY)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c(
      "No Weather Delay"      = "yellow",
      "Minor Weather Delay"   = "cyan",
      "Moderate Weather Delay"= "blue",
      "Severe Weather Delay"  = "red"
    )
  ) +
  labs(title = "Weather Delay Composition by Month",
       x = "Month", y = "Share of Flights", fill = "Weather Delay") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Analysis 1-3: What is the variability of weather delays and arrival delays across months, and what role do outliers play in interpreting their relationship?
var(flights$WEATHER_DELAY, na.rm = TRUE)
sd(flights$WEATHER_DELAY,  na.rm = TRUE)
var(flights$ARRIVAL_DELAY, na.rm = TRUE)
sd(flights$ARRIVAL_DELAY,  na.rm = TRUE)

ggplot(flights, aes(x = MONTH_New, y = WEATHER_DELAY, fill = MONTH_New)) +
  geom_boxplot() +
  labs(title = "Weather Delays by Month (Spread & Outliers)",
       x = "Month", y = "Weather Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

ggplot(flights, aes(x = MONTH_New, y = ARRIVAL_DELAY, fill = MONTH_New)) +
  geom_boxplot() +
  labs(title = "Arrival Delays by Month (Spread & Outliers)",
       x = "Month", y = "Arrival Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

# ---- Analysis 1-4: Regression: ARRIVAL_DELAY ~ WEATHER_DELAY (+ month interaction) ----
r1 <- lm(ARRIVAL_DELAY ~ WEATHER_DELAY, data = flights)
summary(r1)

ggplot(flights, aes(x = WEATHER_DELAY, y = ARRIVAL_DELAY)) +
  geom_point(alpha = 0.25, color = "darkblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Weather Delay vs Arrival Delay (Overall Linear Fit)",
       x = "Weather Delay (min)", y = "Arrival Delay (min)")

# Interaction with month (seasonality)
r2 <- lm(ARRIVAL_DELAY ~ WEATHER_DELAY * MONTH_New, data = flights)
summary(r2)

ggplot(flights, aes(x = WEATHER_DELAY, y = ARRIVAL_DELAY)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  facet_wrap(~ MONTH_New, ncol = 4) +
  labs(title = "Weather vs Arrival Delay by Month ",
       x = "Weather Delay (min)", y = "Arrival Delay (min)")

#more clear table to see the slope
slopes <- emtrends(r2, ~ MONTH_New, var = "WEATHER_DELAY")
slope_table <- as.data.frame(slopes)[, c("MONTH_New", "WEATHER_DELAY.trend")]
colnames(slope_table) <- c("Month", "Slope")
slope_table$Slope <- round(slope_table$Slope, 2)

# 3) Optional: nice color display
if (requireNamespace("formattable", quietly = TRUE)) {
  library(formattable)
  formattable(
    slope_table,
    list(
      Slope = formatter(
        "span",
        style = function(x) {
          r <- rank(x, ties.method = "first")
          col <- ifelse(r <= 3, "red",
                        ifelse(r > (length(x) - 3), "green", "black"))
          style(color = col,
                `font-weight` = ifelse(col == "black", "normal", "bold"))
        },
        format = "f", digits = 2   # <- now fixed at 2 decimals
      )
    )
  )
} else {
  print(slope_table)
}


################################################################################
# OBjective 2: Liew Jia Xin TP075802
# To investigate the impact of airline-related delays on flight arrival delays.
################################################################################
## Analysis 2-1: What are the typical and average airline delays compared to the arrival delays across all flights?
summary(flights[, c("AIRLINE_DELAY", "ARRIVAL_DELAY")])
mean(flights$AIRLINE_DELAY, na.rm=TRUE)
median(flights$AIRLINE_DELAY, na.rm=TRUE)
mean(flights$ARRIVAL_DELAY, na.rm=TRUE)
median(flights$ARRIVAL_DELAY, na.rm=TRUE)

summary_by_month <- flights %>%
  group_by(MONTH_New) %>%
  summarise(
    avg_airline  = mean(AIRLINE_DELAY, na.rm = TRUE),
    median_airline = median(AIRLINE_DELAY, na.rm = TRUE),
    avg_arrival  = mean(ARRIVAL_DELAY, na.rm = TRUE),
    median_arrival = median(ARRIVAL_DELAY, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )
summary_by_month

# Bar charts
ggplot(summary_by_month, aes(x = MONTH_New, y = avg_airline)) +
  geom_col(fill = "purple") +
  labs(title = "Average Airline Delay by Month",
       x= "Month", y = "Average Airline Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(summary_by_month, aes(x = MONTH_New, y = avg_arrival)) +
  geom_col(fill = "orange") +
  labs(title = "Average Arrival Delay by Month",
       x= "Month", y = "Average Arrival Delay (min)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Analysis 2-2: What is the statistical relationship between airline delay and arrival delay?
# Build the model: Arrival delay explained by airline delay
model_airline <- lm(ARRIVAL_DELAY ~ AIRLINE_DELAY, data = flights)

# Show regression summary (coefficients, R², p-values, etc.)
summary(model_airline)

# Extract coefficients (intercept and slope explicitly)
coefficients(model_airline)

# Diagnostic plots (check assumptions: residuals, normality, homoscedasticity)
par(mfrow=c(2,2))   # arrange plots in 2x2 grid
plot(model_airline)

# Scatter plot with regression line for visualization
library(ggplot2)
ggplot(flights, aes(x = AIRLINE_DELAY, y = ARRIVAL_DELAY)) +
  geom_point(alpha=0.3, color="steelblue") +
  geom_smooth(method="lm", se=TRUE, color="red") +
  labs(title="Regression: Airline Delay vs Arrival Delay",
       x="Airline Delay (minutes)",
       y="Arrival Delay (minutes)") +
  theme_minimal()

# Analysis 2-3: What are the typical and average airline delays compared to the arrival delays across all flights?
# Ensure we have no missing values for the test
delays <- flights %>%
  select(AIRLINE_DELAY, ARRIVAL_DELAY) %>%
  drop_na()

# Run paired t-test
t_test_result <- t.test(delays$ARRIVAL_DELAY, delays$AIRLINE_DELAY, paired = TRUE)

# Print result
print(t_test_result)

# Line Plot comparison for visualisation
library(ggplot2)
monthly_summary <- flights %>%
  group_by(MONTH_New) %>%
  summarise(
    avg_airline = mean(AIRLINE_DELAY, na.rm = TRUE),
    avg_arrival = mean(ARRIVAL_DELAY, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(avg_airline, avg_arrival),
               names_to = "Delay_Type", values_to = "Average")

ggplot(monthly_summary, aes(x = MONTH_New, y = Average, 
                            group = Delay_Type, color = Delay_Type)) +
  geom_line(size=1.2) +
  geom_point(size=2) +
  labs(title = "Monthly Average Airline vs Arrival Delays",
       x = "Month", y = "Average Delay (minutes)", color = "Delay Type") +
  scale_color_manual(values = c("avg_airline" = "yellow",  
                                "avg_arrival" = "green")) +
  theme_minimal() +
  theme(
    plot.title = element_text(size=14, face="bold", hjust=0.5, color="darkblue"),
    axis.title = element_text(size=12, face="bold"),
    axis.text.x = element_text(angle=45, hjust=1, color="black"),
    legend.position = "top",
    legend.title = element_text(face="bold")
  )

##########################################################################
# Objective 3 by Kishanea A/P Jeyakumar TP076262
# To evaluate how air system delays contribute to overall flight delays.
###########################################################################
# ANALYSIS 3-1: WHICH AIRLINES HAVE HIGHER OR LOWER AIR SYSTEM DELAYS AND HOW DOES THIS CONTRIBUTE TO OVERALL ARRIVAL DELAYS?

# Calculate descriptive statistics for AIR_SYSTEM_DELAY and ARRIVAL_DELAY by airline
airline_delay_stats <- flights %>%
  group_by(AIRLINE_NAME) %>%
  summarise(
    mean_air_system   = mean(AIR_SYSTEM_DELAY, na.rm = TRUE),
    median_air_system = median(AIR_SYSTEM_DELAY, na.rm = TRUE),
    sd_air_system     = sd(AIR_SYSTEM_DELAY, na.rm = TRUE),
    
    mean_arrival   = mean(ARRIVAL_DELAY, na.rm = TRUE),
    median_arrival = median(ARRIVAL_DELAY, na.rm = TRUE),
    sd_arrival     = sd(ARRIVAL_DELAY, na.rm = TRUE),
    
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(se_air_system = sd_air_system / sqrt(n),
         se_arrival    = sd_arrival / sqrt(n))

# View descriptive statistics in table
print(airline_delay_stats)

# Plot bar chart of mean AIR_SYSTEM_DELAY by airline with error bars
ggplot(airline_delay_stats, aes(x = reorder(AIRLINE_NAME, mean_air_system), y = mean_air_system)) +
  geom_col(fill = "skyblue") +
  geom_errorbar(aes(ymin = mean_air_system - se_air_system, ymax = mean_air_system + se_air_system),
                width = 0.2, colour = "black") +
  labs(title = "Mean Air System Delay by Airline",
       x = "Airline",
       y = "Mean Air System Delay (minutes)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Plot bar chart of mean ARRIVAL_DELAY by airline with error bars
ggplot(airline_delay_stats, aes(x = reorder(AIRLINE_NAME, mean_arrival), y = mean_arrival)) +
  geom_col(fill = "lightcoral") +
  geom_errorbar(aes(ymin = mean_arrival - se_arrival, ymax = mean_arrival + se_arrival),
                width = 0.2, colour = "black") +
  labs(title = "Mean Arrival Delay by Airline",
       x = "Airline",
       y = "Mean Arrival Delay (minutes)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ANALYSIS 3-2: HOW ARE AIR SYSTEM DELAYS RELATED TO ARRIVAL DELAYS?
# Linear regression of AIR_SYSTEM_DELAY on ARRIVAL_DELAY
reg_model <- lm(ARRIVAL_DELAY ~ AIR_SYSTEM_DELAY, data = flights_reg)
summary(reg_model)

library(RColorBrewer)

# Generate colors for 14 airlines
n_airlines <- length(unique(flights_reg$AIRLINE_NAME))
palette <- colorRampPalette(brewer.pal(8, "Set2"))(n_airlines)

# Scatter plot with regression line for the relationship of AIR_SYSTEM_DELAY and ARRIVAL_DELAY
ggplot(flights_reg, aes(x = AIR_SYSTEM_DELAY, y = ARRIVAL_DELAY, color = AIRLINE_NAME)) +
  geom_point(alpha = 0.5, size = 1.2) +  # points per airline
  geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed") + # overall regression
  scale_color_manual(values = palette) +
  labs(
    title = "Relationship between Air System Delay and Arrival Delay",
    x = "Air System Delay (minutes)",
    y = "Arrival Delay (minutes)",
    color = "Airline"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Faceted scatter plot that shows the relationship of AIR_SYSTEM_DELAY and AIRLINE_DELAY for each airline
ggplot(flights_reg, aes(x = AIR_SYSTEM_DELAY, y = ARRIVAL_DELAY, color = AIRLINE_NAME)) +
  geom_point(alpha = 0.4, size = 1) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~ AIRLINE_NAME, scales = "free_y") +
  labs(title = "Air System vs Arrival Delays by Airline",
       x = "Air System Delay (minutes)", y = "Arrival Delay (minutes)") +
  theme_minimal()

# ANALYSIS 3-3: HOW DO VARIATIONS IN AIR SYSTEM DELAYS AMONG AIRLINES AFFECT ARRIVAL DELAYS?

# Summarize dispersion measures
dispersion_stats <- flights %>%
  group_by(AIRLINE_NAME) %>%
  summarise(
    var_air_system = var(AIR_SYSTEM_DELAY, na.rm = TRUE),
    iqr_air_system = IQR(AIR_SYSTEM_DELAY, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(var_air_system))

print(dispersion_stats)

# Air System Delays by Airline
p1 <- ggplot(flights, aes(x = AIRLINE_NAME, y = AIR_SYSTEM_DELAY)) +
  geom_violin(fill = "skyblue", alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, alpha = 0.5) +
  theme_minimal() +
  labs(
    title = "Distribution of Air System Delays by Airline",
    x = "Airline",
    y = "Air System Delay (minutes)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Arrival Delays by Airline
p2 <- ggplot(flights, aes(x = AIRLINE_NAME, y = ARRIVAL_DELAY)) +
  geom_violin(fill = "lightgreen", alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.15, outlier.size = 0.5, alpha = 0.5) +
  theme_minimal() +
  labs(
    title = "Distribution of Arrival Delays by Airline",
    x = "Airline",
    y = "Arrival Delay (minutes)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Show side by side
install.packages("gridExtra")
library(gridExtra)
grid.arrange(p1, p2, ncol = 2)

###############################################################################
# Objective 4 by Muhammad Adam Ikmal Bin Azam Syariff TP075259
# To evaluate the influence of late aircraft delays on flight arrival delays. 
###############################################################################
# Load libraries
library(dplyr)
library(ggplot2)

# -----------------------------
# Load dataset
# -----------------------------
# read the file
df <- read.csv("flights_cleaned1_group.csv", stringsAsFactors = FALSE)


# Preview dataset
head(df)
str(df)
# Analysis 4-1: Which airlines have the highest average late aircraft delays?

airline_late_delay <- df %>%
  group_by(AIRLINE_NAME) %>%
  summarise(avg_late_aircraft_delay = mean(LATE_AIRCRAFT_DELAY, na.rm = TRUE)) %>%
  arrange(desc(avg_late_aircraft_delay))

# Print summary table
print(airline_late_delay)

# Plot average late aircraft delay per airline
ggplot(airline_late_delay, aes(x = reorder(AIRLINE_NAME, -avg_late_aircraft_delay),
                               y = avg_late_aircraft_delay, fill = AIRLINE_NAME)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Average Late Aircraft Delay by Airline",
       x = "Airline",
       y = "Average Late Aircraft Delay (minutes)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Analysis 4-2: How strongly do late aircraft delays correlate with arrival delays?

# Correlation (Pearson)
correlation_value <- cor(df$LATE_AIRCRAFT_DELAY, df$ARRIVAL_DELAY, use = "complete.obs", method = "pearson")
print(paste("Correlation between Late Aircraft Delay and Arrival Delay:", round(correlation_value, 3)))

# Scatter plot with regression line
ggplot(df, aes(x = LATE_AIRCRAFT_DELAY, y = ARRIVAL_DELAY)) +
  geom_point(alpha = 0.3, color = "blue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  theme_minimal() +
  labs(title = "Correlation between Late Aircraft Delay and Arrival Delay",
       x = "Late Aircraft Delay (minutes)",
       y = "Arrival Delay (minutes)")


# Analysis 4-3: How do variations in late aircraft delays among airlines affect arrival delays?
#Display table
airline_summary <- df %>%
  group_by(AIRLINE_NAME) %>%
  summarise(
    count = n(),
    mean_arrival_delay = mean(ARRIVAL_DELAY, na.rm = TRUE),
    median_arrival_delay = median(ARRIVAL_DELAY, na.rm = TRUE),
    min_arrival_delay = min(ARRIVAL_DELAY, na.rm = TRUE),
    max_arrival_delay = max(ARRIVAL_DELAY, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_arrival_delay))

# Print the summary table in console
print(airline_summary)


# Boxplot comparison
ggplot(df, aes(x = AIRLINE_NAME, y = ARRIVAL_DELAY, fill = AIRLINE_NAME)) +
  geom_boxplot(outlier.alpha = 0.3) +
  theme_minimal() +
  labs(title = "Distribution of Arrival Delays across Airlines",
       subtitle = "Grouped by Airline, showing variation in handling late aircraft delays",
       x = "Airline",
       y = "Arrival Delay (minutes)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

