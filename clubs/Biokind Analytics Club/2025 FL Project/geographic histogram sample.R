# Make R Read the csv file
df <- read.csv("BGCDC_memberships_with_distances.csv")

# Distance data exclude NA
distance_data <- df$Distance..miles.[!is.na(df$Distance..miles.)]

# Percentage of valid distance data
total_members <- nrow(df)
used_members <- length(distance_data)
percent_used <- used_members / total_members * 100

cat("After cleaning, we are using", used_members, 
    "members out of", total_members, 
    "(", round(percent_used, 2), "%) for distance analysis.\n")

# Histogram 1: simple one
hist(distance_data,
     main = "Histogram of Member Distance from Club",
     xlab = "Distance (miles)",
     col = "lightblue",
     breaks = 30)

# Histogram 2: one with density line
hist(distance_data, 
     prob = TRUE,
     main = "Distance Distribution with Density",
     xlab = "Distance (miles)",
     col = "pink",
     breaks = 40)

lines(density(distance_data), col = "blue", lwd = 2)

