install.packages(c("readxl", "dplyr", "ggplot2", "lubridate", "viridis", "scales"))
library(readxl)
library(dplyr)
library(ggplot2)
library(lubridate)
library(viridis)
library(scales)

# 1. Read Excel file
# 手动指定列类型，避免 read_excel 因为 BirthDate 混乱而报 warning
attendance <- read_excel(
  "Historical Attendance Data Others.xlsx",
  col_types = c(
    "numeric",  # ParticipantNumber
    "text",     # OrganizationName
    "text",     # BirthDate  改成 text
    "date",     # AttendanceDate
    "text",     # TimeIn
    "text",     # TimeOut
    "text",     # TotalTime
    "numeric",  # TotalSeconds
    "logical",  # AttendanceProvider
    "logical",  # AttendanceProviderType
    "logical"   # AttendanceProviderWithType
  )
)

# Check data
head(attendance)
names(attendance)
summary(attendance)

# 2. Clean and prepare data
attendance_clean <- attendance %>%
  mutate(
    AttendanceDate = as.Date(AttendanceDate),
    TimeInParsed = parse_date_time(
      TimeIn,
      orders = c("I:M p", "I:M:S p", "I:Mp", "H:M", "H:M:S"),
      quiet = TRUE
    ),
    TimeOutParsed = parse_date_time(
      TimeOut,
      orders = c("I:M p", "I:M:S p", "I:Mp", "H:M", "H:M:S"),
      quiet = TRUE
    ),
    HourIn = hour(TimeInParsed),
    HourOut = hour(TimeOutParsed),
    DayOfWeek = wday(AttendanceDate, label = TRUE, abbr = TRUE),
    Month = month(AttendanceDate, label = TRUE, abbr = FALSE),
    WeekStart = floor_date(AttendanceDate, unit = "week"),
    HoursSpent = TotalSeconds / 3600
  ) %>%
  filter(
    !is.na(AttendanceDate),
    !is.na(OrganizationName)
  )

attendance_clean <- attendance_clean %>%
  mutate(
    DayOfWeek = factor(
      DayOfWeek,
      levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
    ),
    Month = factor(
      Month,
      levels = c("January", "February", "March", "April", "May", "June",
                 "July", "August", "September", "October", "November", "December")
    )
  )

# Optional: shorten organization names for cleaner plots
attendance_clean <- attendance_clean %>%
  mutate(
    OrgShort = recode(
      OrganizationName,
      "BGCDC Allied Branch" = "Allied",
      "BGCDC Taft Branch" = "Taft",
      "BGCDC Fitchburg Branch" = "Fitchburg",
      "BGCDC Sun Prairie Branch" = "Sun Prairie",
      "BGCDC Sun Prairie" = "Sun Prairie",
      "BGCDC Dane County/Admin" = "Dane County/Admin",
      "BGC Dane County/Admin" = "Dane County/Admin",
      "BGCDC Walco" = "Walco",
      "BGCDC McKenzie Regional Workforce Center" = "McKenzie",
      .default = OrganizationName
    )
  )

# Check cleaned data
head(attendance_clean)
summary(attendance_clean$HourIn)
table(attendance_clean$DayOfWeek)
table(attendance_clean$OrgShort)

#Lost data check
attendance %>%
  summarise(
    total_rows = n(),
    missing_AttendanceDate = sum(is.na(AttendanceDate)),
    missing_OrganizationName = sum(is.na(OrganizationName)),
    rows_excluded_in_cleaning = sum(is.na(AttendanceDate) | is.na(OrganizationName))
  )

attendance_clean %>%
  summarise(
    cleaned_rows = n(),
    missing_TimeIn = sum(is.na(TimeIn)),
    missing_TimeInParsed = sum(is.na(TimeInParsed)),
    missing_HourIn = sum(is.na(HourIn)),
    missing_TotalSeconds = sum(is.na(TotalSeconds)),
    missing_HoursSpent = sum(is.na(HoursSpent))
  )


#Q7 Graph 1: Overall Attendance by day of week
day_summary <- attendance_clean %>%
  group_by(DayOfWeek) %>%
  summarise(Visits = n(), .groups = "drop")

p1 <- ggplot(day_summary, aes(x = DayOfWeek, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 4) +
  scale_fill_viridis(option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Overall Attendance by Day of Week",
    x = "Day of Week",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.5),
    axis.line.y = element_line(color = "black", linewidth = 0.5),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    axis.text.x = element_text(margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12))
  )

p1

attendance_clean %>%
  filter(OrgShort != "Dane County/Admin") %>%
  count(OrgShort, sort = TRUE)

# Q7 Graph 2: Attendance by Day of Week by Organization
org_day_summary <- attendance_clean %>%
  filter(OrgShort != "Dane County/Admin") %>%
  group_by(OrgShort, DayOfWeek) %>%
  summarise(Visits = n(), .groups = "drop")
#less data
org_day_small <- org_day_summary %>%
  filter(OrgShort %in% c("Walco", "McKenzie")) %>%
  mutate(
    OrgShort = factor(OrgShort, levels = c("Walco", "McKenzie"))
  )

ggplot(org_day_small, aes(x = DayOfWeek, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 3) +
  scale_fill_viridis(option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Attendance by Day of Week: Lower-Volume Organizations",
    x = "Day of Week",
    y = "Number of Attendance Records"
  ) +
  facet_wrap(~ OrgShort, ncol = 2, scales = "free_y") +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12)),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold")
  )
#more data
org_day_large <- org_day_summary %>%
  filter(OrgShort %in% c("Allied", "Sun Prairie", "Taft")) %>%
  mutate(
    OrgShort = factor(OrgShort, levels = c("Allied", "Sun Prairie", "Taft"))
  )

ggplot(org_day_large, aes(x = DayOfWeek, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 3) +
  scale_fill_viridis(option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Attendance by Day of Week: Higher-Volume Organizations",
    x = "Day of Week",
    y = "Number of Attendance Records"
  ) +
  facet_wrap(~ OrgShort, ncol = 3) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12)),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold")
  )

# Q7 Graph 3: Overall Attendance by Hour of Day
hour_summary <- attendance_clean %>%
  filter(!is.na(HourIn)) %>%
  group_by(HourIn) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(hour_summary, aes(x = HourIn, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 4) +
  scale_fill_viridis(option = "D") +
  scale_x_continuous(
    breaks = sort(unique(hour_summary$HourIn)),
    labels = function(x) ifelse(
      x < 12, paste0(x, " AM"),
      ifelse(x == 12, "12 PM", paste0(x - 12, " PM"))
    )
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Overall Attendance by Hour of Day",
    x = "Hour of Day",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12))
  )


# Total Attendance Records by Organization
org_totals <- attendance_clean %>%
  count(OrgShort, name = "AttendanceCount", sort = TRUE)

org_totals

org_totals %>%
  gt() %>%
  cols_label(
    OrgShort = "Organization",
    AttendanceCount = "Attendance Count"
  ) %>%
  fmt_number(
    columns = AttendanceCount,
    decimals = 0,
    use_seps = TRUE
  ) %>%
  tab_header(
    title = md("**Total Attendance Records by Organization**")
  ) %>%
  opt_row_striping() %>%
  tab_options(
    table.font.size = 14,
    heading.align = "center"
  )

top3_orgs <- c("Allied", "Sun Prairie", "Taft")


# Q7 Graph 4: Attendance by Hour of Day by Organization
org_hour_top3 <- attendance_clean %>%
  filter(!is.na(HourIn), OrgShort %in% top3_orgs) %>%
  group_by(OrgShort, HourIn) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(org_hour_top3, aes(x = HourIn, y = Visits, color = OrgShort)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(
    breaks = sort(unique(org_hour_top3$HourIn)),
    labels = function(x) ifelse(
      x < 12, paste0(x, " AM"),
      ifelse(x == 12, "12 PM", paste0(x - 12, " PM"))
    )
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.08))) +
  labs(
    title = "Attendance by Hour of Day for Top Three Organizations",
    x = "Hour of Day",
    y = "Number of Attendance Records",
    color = "Organization"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12))
  )


#Graph 5: Overall Attendance by Month
month_summary <- attendance_clean %>%
  group_by(Month) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(month_summary, aes(x = Month, y = Visits, fill = Visits)) +
  geom_col() +
  geom_text(aes(label = comma(Visits)), vjust = -0.3, size = 3.5) +
  scale_fill_viridis(option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Overall Attendance by Month",
    x = "Month",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12))
  )

# Graph 5: Overall Attendance by Month - Line Graph
month_summary <- attendance_clean %>%
  group_by(Month) %>%
  summarise(Visits = n(), .groups = "drop")

ggplot(month_summary, aes(x = Month, y = Visits, group = 1)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  geom_label(aes(label = comma(Visits)), nudge_x = 0.3, nudge_y = 600, size = 3.5, label.size = 0, fill = "white")+
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
  labs(
    title = "Overall Attendance by Month",
    x = "Month",
    y = "Number of Attendance Records"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", linewidth = 0.3),
    axis.line.y = element_line(color = "black", linewidth = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5)),
    axis.text.y = element_text(margin = margin(r = 5)),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15)),
    plot.title = element_text(hjust = 0.5, margin = margin(b = 12))
  )