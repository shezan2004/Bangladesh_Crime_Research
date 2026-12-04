
# =========================================
# PART 3: EXPLORATORY DATA ANALYSIS
# STEP 1: YEAR-WISE CRIME ANALYSIS
# =========================================

# 1. Load cleaned dataset
crime_eda <- read.csv("crime_data_cleaned.csv")

# 2. Convert date column
crime_eda$date <- as.Date(crime_eda$date)

# 3. Calculate yearly total cases
yearly_crime <- aggregate(
  total_cases ~ year,
  data = crime_eda,
  FUN = sum
)

# 4. View yearly totals
print(yearly_crime)

# 5. Count available months each year
months_per_year <- aggregate(
  month_number ~ year,
  data = unique(
    crime_eda[, c("year", "month_number")]
  ),
  FUN = length
)

names(months_per_year)[2] <- "available_months"

# 6. Combine results
yearly_crime <- merge(
  yearly_crime,
  months_per_year,
  by = "year"
)

# 7. Calculate average cases per month
yearly_crime$monthly_average <- (
  yearly_crime$total_cases /
    yearly_crime$available_months
)

# 8. Display final table
print(yearly_crime)


# ==========================================
# PART 3 - STEP 2
# YEAR-WISE CRIME TREND VISUALIZATION
# ==========================================

# Run this only once
install.packages("ggplot2")

# Load package
library(ggplot2)


# Create Year-wise Trend Graph

p1 <- ggplot(
  yearly_crime,
  aes(x = year, y = monthly_average)
) +
  geom_line(
    color = "#2463A6",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#D55E00",
    size = 3
  ) +
  scale_x_continuous(
    breaks = 2019:2026
  ) +
  scale_y_continuous(
    labels = scales::comma
  ) +
  labs(
    title = "Monthly Average Reported Crime Cases in Bangladesh",
    subtitle = "2019–2026 | 2026 includes January–June only",
    x = "Year",
    y = "Average Reported Cases per Month",
    caption = "Source: Bangladesh Police Crime Statistics"
  ) +
  theme_minimal(
    base_size = 13
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40"),
    panel.grid.minor = element_blank()
  )

# Display graph
print(p1)


# Create a folder for figures
dir.create(
  "figures",
  showWarnings = FALSE
)

# Save high-resolution graph
ggsave(
  filename = "figures/yearly_crime_trend.png",
  plot = p1,
  width = 10,
  height = 6,
  dpi = 300
)

# Verify the file
file.exists(
  "figures/yearly_crime_trend.png"
)


dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/yearly_crime_trend.png",
  plot = p1,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

file.exists("figures/yearly_crime_trend.png")



# =========================================
# PART 3 - STEP 3.1
# MONTHLY CRIME TREND ANALYSIS
# =========================================

# 1. Calculate monthly total crime cases
monthly_crime <- aggregate(
  total_cases ~ date,
  data = crime_eda,
  FUN = sum
)

# 2. Sort by date
monthly_crime <- monthly_crime[
  order(monthly_crime$date),
]

# 3. View first 10 months
head(monthly_crime, 10)

# 4. View last 10 months
tail(monthly_crime, 10)

# 5. Verify total months
nrow(monthly_crime)

# 6. Summary statistics
summary(monthly_crime$total_cases)


# =========================================
# PART 3 - STEP 3.2
# MONTHLY CRIME TIME-SERIES GRAPH
# =========================================

library(ggplot2)

# Create monthly time-series graph
p2 <- ggplot(
  monthly_crime,
  aes(x = date, y = total_cases)
) +
  geom_line(
    color = "#2166AC",
    linewidth = 1
  ) +
  geom_point(
    color = "#D95F02",
    size = 1.5
  ) +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y"
  ) +
  scale_y_continuous(
    labels = scales::comma
  ) +
  labs(
    title = "Monthly Reported Crime Cases in Bangladesh",
    subtitle = "January 2019 - June 2026",
    x = "Year",
    y = "Monthly Reported Cases",
    caption = "Source: Bangladesh Police Crime Statistics"
  ) +
  theme_minimal(
    base_size = 13
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Display graph
print(p2)


# Save graph for research paper
ggsave(
  filename = "figures/monthly_crime_trend.png",
  plot = p2,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Verify
file.exists("figures/monthly_crime_trend.png")


# ==========================================
# PART 3 - STEP 3.3
# TIME SERIES DECOMPOSITION
# ==========================================

# 1. Convert monthly data into time series
crime_ts <- ts(
  monthly_crime$total_cases,
  start = c(2019, 1),
  frequency = 12
)

# 2. Check time series information
start(crime_ts)
end(crime_ts)
frequency(crime_ts)

# 3. View first 12 observations
head(crime_ts, 12)




# 4. Apply STL decomposition
crime_stl <- stl(
  crime_ts,
  s.window = "periodic",
  robust = TRUE
)

# 5. Plot decomposition
plot(
  crime_stl,
  main = "STL Decomposition of Monthly Reported Crime"
)


# =====================================
# PART 3 - STEP 3.4
# SAVE STL DECOMPOSITION
# =====================================

# Ensure figures folder exists
dir.create("figures", showWarnings = FALSE)

# Save STL graph as PNG
png(
  filename = "figures/stl_decomposition.png",
  width = 2400,
  height = 1600,
  res = 300
)

plot(
  crime_stl,
  main = "STL Decomposition of Monthly Reported Crime"
)

dev.off()

# Verify saved file
file.exists("figures/stl_decomposition.png")





# =====================================
# PART 3 - STEP 4.1
# MONTHLY SEASONALITY ANALYSIS
# =====================================

# 1. Extract month number from date
monthly_crime$month_number <- as.integer(
  format(monthly_crime$date, "%m")
)

# 2. Calculate average for each month
seasonal_summary <- aggregate(
  total_cases ~ month_number,
  data = monthly_crime,
  FUN = mean
)

# 3. Add month names
seasonal_summary$month <- month.name[
  seasonal_summary$month_number
]

# 4. Count observations for each month
month_count <- aggregate(
  total_cases ~ month_number,
  data = monthly_crime,
  FUN = length
)

names(month_count)[2] <- "observations"

# 5. Combine tables
seasonal_summary <- merge(
  seasonal_summary,
  month_count,
  by = "month_number"
)

# 6. Rename average column
names(seasonal_summary)[2] <- "average_cases"

# 7. Display monthly seasonality table
print(seasonal_summary)



# =========================================
# PART 3 - STEP 4.2
# MONTHLY SEASONALITY BAR CHART
# =========================================

library(ggplot2)

# Set months in correct order
seasonal_summary$month <- factor(
  seasonal_summary$month,
  levels = month.name
)

# Create bar chart
p3 <- ggplot(
  seasonal_summary,
  aes(x = month, y = average_cases)
) +
  geom_col(
    fill = "#2764A5",
    width = 0.7
  ) +
  geom_text(
    aes(label = round(average_cases)),
    vjust = -0.4,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = scales::comma,
    limits = c(0, 20000)
  ) +
  labs(
    title = "Average Monthly Reported Crime Cases in Bangladesh",
    subtitle = "2019–2026 | January–June: 8 years; July–December: 7 years",
    x = "Month",
    y = "Average Reported Cases",
    caption = "Source: Bangladesh Police Crime Statistics"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# Display chart
print(p3)



# Save monthly seasonality chart
ggsave(
  filename = "figures/monthly_seasonality.png",
  plot = p3,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Verify
file.exists("figures/monthly_seasonality.png")




# =========================================
# PART 3 - STEP 5.1
# POLICE UNIT-WISE CRIME ANALYSIS
# =========================================

# 1. Calculate average monthly cases per unit
unit_crime <- aggregate(
  total_cases ~ unit,
  data = crime_eda,
  FUN = mean
)

# 2. Rename column
names(unit_crime)[2] <- "average_cases"

# 3. Sort highest to lowest
unit_crime <- unit_crime[
  order(-unit_crime$average_cases),
]

# 4. View results
print(unit_crime)

# 5. Count police units
nrow(unit_crime)


# =========================================
# PART 3 - STEP 5.2
# POLICE UNIT-WISE BAR CHART
# =========================================

library(ggplot2)

# 1. Order police units by average cases
unit_crime$unit <- factor(
  unit_crime$unit,
  levels = unit_crime$unit[
    order(unit_crime$average_cases)
  ]
)

# 2. Create horizontal bar chart
p4 <- ggplot(
  unit_crime,
  aes(x = unit, y = average_cases)
) +
  geom_col(
    fill = "#2563A6",
    width = 0.75
  ) +
  geom_text(
    aes(label = round(average_cases)),
    hjust = -0.15,
    size = 3.3
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.14))
  ) +
  labs(
    title = "Average Monthly Reported Cases by Police Unit",
    subtitle = "Bangladesh | January 2019 - June 2026",
    x = "Police Unit",
    y = "Average Reported Cases per Month",
    caption = "Source: Bangladesh Police Crime Statistics"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

# 3. Display chart
print(p4)




# Ensure folder exists
dir.create("figures", showWarnings = FALSE)

# Save high-resolution figure
ggsave(
  filename = "figures/police_unit_comparison.png",
  plot = p4,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Verify file
file.exists("figures/police_unit_comparison.png")



# Save Police Unit Comparison Graph

dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/police_unit_comparison.png",
  plot = p4,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white"
)

file.exists("figures/police_unit_comparison.png")


# =========================================
# PART 3 - STEP 6.1
# CRIME CATEGORY-WISE ANALYSIS
# =========================================

# 1. Select crime categories
crime_categories <- c(
  "dacoity",
  "robbery",
  "murder",
  "speedy_trial",
  "riot",
  "woman_child_repression",
  "kidnapping",
  "police_assault",
  "burglary",
  "theft",
  "other_cases",
  "recovery_cases"
)

# 2. Calculate total cases per category
category_totals <- colSums(
  crime_eda[, crime_categories]
)

# 3. Convert result into a data frame
category_summary <- data.frame(
  category = names(category_totals),
  total_cases = as.numeric(category_totals)
)

# 4. Sort categories from highest to lowest
category_summary <- category_summary[
  order(-category_summary$total_cases),
]

# 5. Calculate percentage contribution
category_summary$percentage <- round(
  category_summary$total_cases /
    sum(category_summary$total_cases) * 100,
  2
)

# 6. Display final result
print(category_summary)

# 7. Verify total
sum(category_summary$total_cases)

sum(crime_eda$total_cases)



# =========================================
# PART 3 - STEP 6.2
# CRIME CATEGORY DISTRIBUTION GRAPH
# =========================================

library(ggplot2)

# 1. Create readable category names
category_summary$category_label <- gsub(
  "_", " ", category_summary$category
)

category_summary$category_label <- tools::toTitleCase(
  category_summary$category_label
)

# 2. Sort categories for horizontal graph
category_summary$category_label <- factor(
  category_summary$category_label,
  levels = category_summary$category_label[
    order(category_summary$total_cases)
  ]
)

# 3. Create horizontal bar chart
p5 <- ggplot(
  category_summary,
  aes(x = category_label, y = total_cases)
) +
  geom_col(
    fill = "#2563A6",
    width = 0.75
  ) +
  geom_text(
    aes(
      label = paste0(
        scales::comma(total_cases),
        " (", percentage, "%)"
      )
    ),
    hjust = -0.1,
    size = 3.4
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "Distribution of Reported Police Cases by Category",
    subtitle = "Bangladesh | January 2019 - June 2026",
    x = "Case Category",
    y = "Total Recorded Cases",
    caption = "Source: Bangladesh Police Crime Statistics"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

# 4. Display graph
print(p5)




# Ensure figures folder exists
dir.create("figures", showWarnings = FALSE)

# Save chart
ggsave(
  filename = "figures/crime_category_distribution.png",
  plot = p5,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Verify saved graph
file.exists("figures/crime_category_distribution.png")



# =========================================
# PART 3 - STEP 6.3
# SAVE CATEGORY DISTRIBUTION GRAPH
# =========================================

dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/crime_category_distribution.png",
  plot = p5,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

file.exists("figures/crime_category_distribution.png")

