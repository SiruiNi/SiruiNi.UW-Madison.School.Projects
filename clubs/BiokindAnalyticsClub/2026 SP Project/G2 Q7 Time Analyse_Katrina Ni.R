install.packages(c("readxl", "dplyr", "ggplot2", "lubridate", "viridis"))
library(readxl)
library(dplyr)
library(ggplot2)
library(lubridate)
library(viridis)
library(scales)

#read excel file
attendance <- read_excel("Historical Attendance Data Schools.xlsx")
head(attendance)
names(attendance)

#Clean and prepare the data
attendance_clean <- attendance %>%
  mutate(
    AttendanceDate = as.Date(AttendanceDate),
    TimeInParsed = parse_date_time(TimeIn, orders = c("I:M p", "H:M:S", "H:M")),
    HourIn = hour(TimeInParsed),
    DayOfWeek = wday(AttendanceDate, label = TRUE, abbr = FALSE),
    Month = month(AttendanceDate, label = TRUE, abbr = FALSE),
    WeekStart = floor_date(AttendanceDate, unit = "week")
  )

#Sort Week
attendance_clean <- attendance_clean %>%
  mutate(
    DayOfWeek = factor(
      DayOfWeek,
      levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
    )
  )

#check
head(attendance_clean)
summary(attendance_clean$HourIn)
table(attendance_clean$DayOfWeek)

#Q7 Graph 1: Overall Attendance by day of week
day_summary <- attendance_clean %>%
  group_by(DayOfWeek) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(day_summary, aes(x = DayOfWeek, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 4) +
  scale_fill_viridis(option = "D") +
  labs(
    title = "Overall Attendance by Day of Week",
    x = "Day of Week",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Q7 Graph 2: Each Organization Attendance by Day of Week
org_day_summary <- attendance_clean %>%
  group_by(OrganizationName, DayOfWeek) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(org_day_summary, aes(x = DayOfWeek, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 2.8) +
  scale_fill_viridis(option = "D") +
  labs(
    title = "Attendance by Day of Week by Organization",
    x = "Day of Week",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(legend.position = "none",
        panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
  facet_wrap(~ OrganizationName)

#Q7 Graph 3: Overall Attendance by Hour of Day
hour_summary <- attendance_clean %>%
  filter(!is.na(HourIn)) %>%
  group_by(HourIn) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(hour_summary, aes(x = HourIn, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 4) +
  scale_fill_viridis(option = "D", direction = 1) +
  labs(
    title = "Overall Attendance by Hour of Day",
    x = "Hour of Day",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

#Q7 Graph 3: Overall Attendance by Hour of Day
hour_summary <- attendance_clean %>%
  filter(!is.na(HourIn)) %>%
  group_by(HourIn) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(hour_summary, aes(x = HourIn, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 4) +
  scale_fill_viridis(option = "D", direction = 1) +
  scale_x_continuous(
    breaks = sort(unique(hour_summary$HourIn)),
    labels = function(x) ifelse(
      x < 12, paste0(x, " AM"),
      ifelse(x == 12, "12 PM", paste0(x - 12, " PM"))
    )
  ) +
  labs(
    title = "Overall Attendance by Hour of Day",
    x = "Hour of Day",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Q7 Graph 4: Attendance by Hour of Day by Organization
org_hour_summary <- attendance_clean %>%
  filter(!is.na(HourIn)) %>%
  group_by(OrganizationName, HourIn) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(org_hour_summary, aes(x = HourIn, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 2.8) +
  scale_fill_viridis(option = "D", direction = 1) +
  scale_x_continuous(
    breaks = sort(unique(org_hour_summary$HourIn)),
    labels = function(x) ifelse(
      x < 12, paste0(x, " AM"),
      ifelse(x == 12, "12 PM", paste0(x - 12, " PM"))
    )
  ) +
  labs(
    title = "Attendance by Hour of Day by Organization",
    x = "Hour of Day",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.1),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  facet_wrap(~ OrganizationName)

#check what is 0
attendance_clean %>%
  filter(HourIn == 0) %>%
  select(OrganizationName, AttendanceDate, TimeIn, TimeOut, TotalTime) %>%
  head(20)
#Might be something wrong with the data here!

# Q7 Graph 5: Time Spent in Hours by Organization (base R boxplot)
attendance_hours$OrgShort <- dplyr::recode(
  attendance_hours$OrganizationName,
  "BGCDC East High" = "East H",
  "BGCDC La Follette High" = "La Follette H",
  "BGCDC Memorial High" = "Memorial H",
  "BGCDC West High" = "West H"
)

# make order consistent
attendance_hours$OrgShort <- factor(
  attendance_hours$OrgShort,
  levels = c("East H", "La Follette H", "Memorial H", "West H")
)

# enlarge bottom margin for rotated labels
par(mar = c(8, 4, 4, 2) + 0.1)

# boxplot without default x labels
boxplot(
  HoursSpent ~ OrgShort,
  data = attendance_hours,
  main = "Boxplot of Hours Spent per Visit",
  xlab = "",
  ylab = "Hours Spent",
  col = "lightblue",
  border = "gray40",
  xaxt = "n"
)
# add custom 45-degree x-axis labels
labels <- levels(attendance_hours$OrgShort)
text(
  x = 1:length(labels),
  y = par("usr")[3] - 0.2,
  labels = labels,


  xpd = TRUE,
  cex = 0.9
)
mtext("Organization", side = 1, line = 3)

#visible data:
summary_hours <- attendance_hours %>%
  group_by(OrganizationName) %>%
  summarise(
    avg_hours = mean(HoursSpent),
    median_hours = median(HoursSpent),
    .groups = "drop"
  )
summary_hours %>%
  mutate(
    avg_hours = round(avg_hours, 2),
    median_hours = round(median_hours, 2)
  ) %>%
  arrange(desc(avg_hours))
library(knitr)

summary_hours %>%
  mutate(
    avg_hours = round(avg_hours, 2),
    median_hours = round(median_hours, 2)
  ) %>%
  kable()
