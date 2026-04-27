library(readxl)
library(dplyr)
library(lubridate)
library(stringr)
library(ggplot2)
library(viridis)
library(scales)
library(janitor)
library(gt)
library(tidyr)


# =========================
# 1. Read data
# =========================
attendance <- read_excel("Historical Attendance Data Others.xlsx") %>%
  clean_names()

membership <- read_excel("Historical Membership Data Others.xlsx") %>%
  clean_names()

# Optional check
names(attendance)
names(membership)

# =========================
# 2. Fixed income order
# =========================
income_order <- c(
  "Missing / Unknown",
  "$85,000 and above",
  "$75,000-$84,999",
  "$50,000-$74,999",
  "$25,000-$49,999",
  "$24,999 and under"
)

income_order_plot <- c(
  "Missing / Unknown",
  "$24,999 and under",
  "$25,000-$49,999",
  "$50,000-$74,999",
  "$75,000-$84,999",
  "$85,000 and above"
)

# =========================
# 3. Clean attendance data
# =========================
attendance_clean <- attendance %>%
  mutate(
    participant_number = as.numeric(participant_number),
    attendance_date = as.Date(attendance_date),
    birth_date_att = suppressWarnings(as.Date(as.numeric(birth_date), origin = "1899-12-30")),
    time_in_parsed = parse_date_time(
      time_in,
      orders = c("I:M p", "I:M:S p", "I:Mp", "H:M", "H:M:S"),
      quiet = TRUE
    ),
    time_out_parsed = parse_date_time(
      time_out,
      orders = c("I:M p", "I:M:S p", "I:Mp", "H:M", "H:M:S"),
      quiet = TRUE
    ),
    hour_in = hour(time_in_parsed),
    hour_out = hour(time_out_parsed),
    month_start = floor_date(attendance_date, "month"),
    hours_spent = total_seconds / 3600
  ) %>%
  filter(
    !is.na(participant_number),
    !is.na(attendance_date),
    !is.na(organization_name)
  ) %>%
  distinct() %>%
  filter(
    is.na(hours_spent) | (hours_spent >= 0 & hours_spent <= 12)
  )

# =========================
# 4. Clean membership data
# =========================
membership_clean <- membership %>%
  mutate(
    participant_number = as.numeric(participant_number),
    birth_date_mem = suppressWarnings(as.Date(as.numeric(birth_date), origin = "1899-12-30")),
    household_postal_code = as.character(household_postal_code),
    family_size = suppressWarnings(as.numeric(family_size)),
    total_in_household = suppressWarnings(as.numeric(total_in_household)),
    income_category = str_trim(as.character(income_category)),
    income_group_plot = case_when(
      is.na(income_category) | income_category == "" | income_category == "Unknown" ~ "Missing / Unknown",
      income_category == "$85,000 and above" ~ "$85,000 and above",
      income_category == "$75,000-$84,999" ~ "$75,000-$84,999",
      income_category == "$50,000-$74,999" ~ "$50,000-$74,999",
      income_category == "$25,000-$49,999" ~ "$25,000-$49,999",
      income_category == "$24,999 and under" ~ "$24,999 and under",
      TRUE ~ "Missing / Unknown"
    ),
    income_group_plot = factor(income_group_plot, levels = income_order)
  ) %>%
  filter(!is.na(participant_number)) %>%
  distinct()

# Optional check
membership_clean %>% count(income_group_plot, sort = FALSE)

# =========================
# 5. Deduplicate membership
# =========================
first_non_missing <- function(x) {
  if (is.character(x)) {
    x <- x[!is.na(x) & str_trim(x) != ""]
  } else {
    x <- x[!is.na(x)]
  }
  if (length(x) == 0) return(NA)
  x[1]
}

membership_one <- membership_clean %>%
  group_by(participant_number) %>%
  summarise(
    organization_name = first_non_missing(organization_name),
    birth_date_mem = first_non_missing(birth_date_mem),
    household_address_type = first_non_missing(household_address_type),
    household_postal_code = first_non_missing(household_postal_code),
    family_size = first_non_missing(family_size),
    total_in_household = first_non_missing(total_in_household),
    household_type = first_non_missing(household_type),
    family_setting = first_non_missing(family_setting),
    income_category = first_non_missing(income_category),
    income_group_plot = first_non_missing(as.character(income_group_plot)),
    household_economic_status = first_non_missing(household_economic_status),
    .groups = "drop"
  ) %>%
  mutate(
    income_group_plot = factor(income_group_plot, levels = income_order)
  )

# =========================
# 6. Merge attendance + membership
# =========================
analysis_data <- attendance_clean %>%
  left_join(
    membership_one %>%
      select(participant_number, income_group_plot),
    by = "participant_number"
  ) %>%
  mutate(
    income_group_plot = case_when(
      is.na(income_group_plot) ~ "Missing / Unknown",
      TRUE ~ as.character(income_group_plot)
    ),
    income_group_plot = factor(income_group_plot, levels = income_order)
  )

# =========================
# 7. Participant-level engagement
# =========================
participant_engagement_income <- analysis_data %>%
  group_by(participant_number, income_group_plot) %>%
  summarise(
    attendance_count = n(),
    total_hours = sum(hours_spent, na.rm = TRUE),
    avg_hours_per_visit = if (all(is.na(hours_spent))) NA_real_ else mean(hours_spent, na.rm = TRUE),
    active_months = n_distinct(month_start),
    .groups = "drop"
  ) %>%
  mutate(
    income_group_plot = factor(income_group_plot, levels = income_order)
  )

# =========================
# Table 1: Income Category Composition
# =========================
income_composition_table <- membership_one %>%
  count(income_group_plot, name = "youth_n", .drop = FALSE) %>%
  mutate(
    pct = youth_n / sum(youth_n),
    pct_label = percent(pct, accuracy = 0.1),
    income_group_plot = factor(income_group_plot, levels = income_order)
  ) %>%
  select(
    `Income Category` = income_group_plot,
    `Number of Youth` = youth_n,
    `Percent of Total` = pct_label
  )

income_composition_table

# =========================
# Table 2: Attendance Summary by Income Category
# =========================
income_engagement_table <- participant_engagement_income %>%
  group_by(income_group_plot, .drop = FALSE) %>%
  summarise(
    youth_n = n(),
    mean_attendance = round(mean(attendance_count, na.rm = TRUE), 2),
    mean_total_hours = round(mean(total_hours, na.rm = TRUE), 0),
    mean_avg_hours_per_visit = round(mean(avg_hours_per_visit, na.rm = TRUE), 1),
    mean_active_months = round(mean(active_months, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(
    income_group_plot = factor(as.character(income_group_plot), levels = income_order_plot)
  ) %>%
  select(
    `Income Category` = income_group_plot,
    `Number of Youth` = youth_n,
    `Avg Visits per Child` = mean_attendance,
    `Avg Total Hours` = mean_total_hours,
    `Avg Hours per Visit` = mean_avg_hours_per_visit,
    `Avg Active Months` = mean_active_months
  )

income_engagement_table %>%
  gt() %>%
  tab_header(
    title = "Attendance Summary by Income Category"
  ) %>%
  cols_label(
    `Income Category` = "Income Category",
    `Number of Youth` = "Youth",
    `Avg Visits per Child` = "Avg Visits"
  ) %>%
  fmt_number(
    columns = c(`Number of Youth`),
    decimals = 0
  ) %>%
  fmt_number(
    columns = c(`Avg Visits per Child`),
    decimals = 2
  ) %>%
  fmt_number(
    columns = c(`Avg Total Hours`),
    decimals = 0
  ) %>%
  fmt_number(
    columns = c(`Avg Hours per Visit`, `Avg Active Months`),
    decimals = 1
  ) %>%
  cols_align(
    align = "center",
    columns = everything()
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "#f7f9fb"),
      cell_text(weight = "bold")
    ),
    locations = cells_column_labels(everything())
  )

income_engagement_table

# =========================
# Summary data for graphs
# =========================
income_metric_summary <- participant_engagement_income %>%
  mutate(
    income_group_plot = factor(as.character(income_group_plot), levels = income_order_plot)
  ) %>%
  group_by(income_group_plot, .drop = FALSE) %>%
  summarise(
    youth_n = sum(!is.na(participant_number)),
    avg_visits = mean(attendance_count, na.rm = TRUE),
    avg_total_hours = mean(total_hours, na.rm = TRUE),
    avg_hours_per_visit = mean(avg_hours_per_visit, na.rm = TRUE),
    avg_active_months = mean(active_months, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    visits_label = round(avg_visits, 1),
    total_hours_label = round(avg_total_hours, 1),
    hours_per_visit_label = round(avg_hours_per_visit, 1),
    active_months_label = round(avg_active_months, 1)
  )

# 0. Custom theme
theme_clean_custom <- function() {
  theme_classic(base_size = 10) +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_blank(),
      
      axis.line.x = element_line(color = "black", linewidth = 0.8),
      axis.line.y = element_line(color = "black", linewidth = 0.8),
      axis.ticks = element_line(color = "black", linewidth = 0.8),
      
      axis.text = element_text(size = 10, color = "black"),
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        margin = margin(t = 6)
      ),
      axis.text.y = element_text(
        margin = margin(r = 6)
      ),
      
      axis.title.x = element_text(
        face = "bold",
        size = 10,
        margin = margin(t = 15)
      ),
      axis.title.y = element_text(
        face = "bold",
        size = 10,
        margin = margin(r = 15)
      ),
      
      plot.title = element_text(
        size = 12,
        hjust = 0.5,
        margin = margin(b = 14)
      ),
      
      strip.text = element_text(size = 10),
      
      plot.margin = margin(t = 18, r = 18, b = 18, l = 18)
    )
}
# =========================
# Graph 1: Average Visits
# =========================
plot_avg_visits <- ggplot(
  income_metric_summary,
  aes(x = income_group_plot, y = avg_visits, fill = avg_visits)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = visits_label),
    vjust = -0.35,
    size = 4,
    fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "viridis", end = 0.95) +
  labs(
    title = "Average Visits",
    x = "Income Category",
    y = "Average Visits per Child"
  ) +
  scale_x_discrete(expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(
    limits = c(0, max(income_metric_summary$avg_visits, na.rm = TRUE) * 1.16),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_clean_custom() +
  guides(fill = "none")

plot_avg_visits

# =========================
# Graph 2: Average Total Hours
# =========================
plot_avg_total_hours <- ggplot(
  income_metric_summary,
  aes(x = income_group_plot, y = avg_total_hours, fill = avg_total_hours)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = total_hours_label),
    vjust = -0.35,
    size = 4,
    fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "viridis", end = 0.95) +
  labs(
    title = "Average Total Hours",
    x = "Income Category",
    y = "Average Total Hours"
  ) +
  scale_x_discrete(expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(
    limits = c(0, max(income_metric_summary$avg_total_hours, na.rm = TRUE) * 1.16),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_clean_custom() +
  guides(fill = "none")

plot_avg_total_hours

# =========================
# Graph 3: Average Hours per Visit
# =========================
plot_avg_hours_per_visit <- ggplot(
  income_metric_summary,
  aes(x = income_group_plot, y = avg_hours_per_visit, fill = avg_hours_per_visit)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = hours_per_visit_label),
    vjust = -0.35,
    size = 4,
    fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "viridis", end = 0.95) +
  labs(
    title = "Average Hours per Visit",
    x = "Income Category",
    y = "Average Hours per Visit"
  ) +
  scale_x_discrete(expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(
    limits = c(0, max(income_metric_summary$avg_hours_per_visit, na.rm = TRUE) * 1.16),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_clean_custom() +
  guides(fill = "none")

plot_avg_hours_per_visit

# =========================
# Graph 4: Average Active Months
# =========================
plot_avg_active_months <- ggplot(
  income_metric_summary,
  aes(x = income_group_plot, y = avg_active_months, fill = avg_active_months)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = active_months_label),
    vjust = -0.35,
    size = 4,
    fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "viridis", end = 0.95) +
  labs(
    title = "Average Active Months",
    x = "Income Category",
    y = "Average Active Months"
  ) +
  scale_x_discrete(expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(
    limits = c(0, max(income_metric_summary$avg_active_months, na.rm = TRUE) * 1.16),
    expand = c(0, 0)
  ) +
  coord_cartesian(clip = "off") +
  theme_clean_custom() +
  guides(fill = "none")

plot_avg_active_months

library(ggtext)
theme_clean_custom <- function() {
  theme_classic(base_size = 14) +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_blank(),
      
      axis.line.x = element_line(color = "black", linewidth = 0.6),
      axis.line.y = element_line(color = "black", linewidth = 0.6),
      axis.ticks = element_line(color = "black", linewidth = 0.4),
      
      axis.text = element_text(size = 8, color = "grey25"),
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        margin = margin(t = 8)
      ),
      axis.text.y = element_text(
        margin = margin(r = 8)
      ),
      
      axis.title.x = element_text(
        face = "bold",
        size = 10,
        margin = margin(t = 20)
      ),
      axis.title.y = element_text(
        face = "bold",
        size = 10,
        margin = margin(r = 20)
      ),
      
      plot.title = element_text(
        face = "bold",
        size = 14,
        hjust = 0.5,
        margin = margin(b = 16)
      ),
      
      # 去掉 facet 标题背景框
      strip.background = element_blank(),
      
      # facet 标题支持下划线
      strip.text = ggtext::element_markdown(
        size = 8,
        face = "plain",
        hjust = 0.5
      ),
      
      plot.margin = margin(t = 18, r = 18, b = 18, l = 18)
    )
}
# =========================
# Facet graph
# =========================
income_metric_long <- income_metric_summary %>%
  select(
    income_group_plot,
    avg_visits,
    avg_total_hours,
    avg_hours_per_visit,
    avg_active_months
  ) %>%
  pivot_longer(
    cols = -income_group_plot,
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(
      metric,
      avg_visits = "<span style='text-decoration: underline;'>Average Visits</span>",
      avg_total_hours = "<span style='text-decoration: underline;'>Average Total Hours</span>",
      avg_hours_per_visit = "<span style='text-decoration: underline;'>Average Hours per Visit</span>",
      avg_active_months = "<span style='text-decoration: underline;'>Average Active Months</span>"
    ),
    label_text = case_when(
      grepl("Average Visits", metric) ~ format(round(value, 1), nsmall = 1),
      grepl("Average Total Hours", metric) ~ format(round(value, 1), nsmall = 1),
      grepl("Average Hours per Visit", metric) ~ format(round(value, 1), nsmall = 1),
      grepl("Average Active Months", metric) ~ format(round(value, 1), nsmall = 1)
    )
  )

plot_income_metrics_facet <- ggplot(
  income_metric_long,
  aes(x = income_group_plot, y = value, fill = value)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = label_text),
    vjust = -0.25,
    size = 3,
    fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "viridis", end = 0.95) +
  facet_wrap(~ metric, scales = "free_y", ncol = 2) +
  labs(
    title = "Attendance Metrics by Income Category",
    x = "Income Category",
    y = "Value"
  ) +
  scale_x_discrete(expand = expansion(mult = c(0.04, 0.04))) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  coord_cartesian(clip = "off") +
  theme_clean_custom() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      margin = margin(t = 8)
    )
  ) +
  guides(fill = "none")

plot_income_metrics_facet
