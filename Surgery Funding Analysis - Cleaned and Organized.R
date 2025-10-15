#Dependencies ####
library(dplyr)
library(ggrepel)
library(stringr)
library(readr)
library(purrr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(RColorBrewer)
library(scales)
library(priceR)
library(dplyr)
library(ggplot2)
library(viridis)
library(ggpubr)
library(flextable)
library(dplyr)
library(lubridate)
library(tidyr)
library(purrr)
library(dplyr)
library(gtsummary)
library(flextable)
library(MASS)


pacman::p_load(
  here,         # File locator
  tidyverse,    # data management + ggplot2 graphics, 
  rio,          # File import
  stringr,      # manipulate text strings 
  purrr,        # loop over objects in a tidy way
  gtsummary,    # summary statistics and tests 
  broom,        # tidy up results from regressions
  lmtest,       # likelihood-ratio tests
  parameters,   # alternative to tidy up results from regressions
  see          # alternative to visualise forest plots
)

#Data Loading ####

daly_yld_yll<- read_csv("DALY-YLD-YLL.csv")

merged_data <- read_csv("Merged_All.csv")
data_2023 <- read_csv("2023_24Mar2025_032107.csv")
data_2024 <- read_csv("2024_24Mar2025_092347.csv")
merged_data <- bind_rows(
  data_2023,
  data_2024,
  merged_data
)

subspecialties_new_2021 <- read_csv("Updated Subspecialties since 2021 - subspecialties_unique.csv")
subspecialties_new <- read_csv("Updated Subspecialties - subspecialties_unique.csv")

# Remove all data with Fiscal Year >2024
merged_data <- merged_data %>%
  filter(`Fiscal Year` <= 2024)

# Remove Duplicates
merged_unique <- merged_data %>%
  distinct(`Application ID`, .keep_all = TRUE)

subspecialties_new_2021 <- subspecialties_new_2021 %>%
  distinct(`Application ID`, .keep_all = TRUE)

subspecialties_new <- subspecialties_new %>%
  distinct(`Application ID`, .keep_all = TRUE)

# Adjust values for inflation for All Data####
data_2024 <- merged_unique %>%
  filter(`Fiscal Year` == 2024) %>%
  mutate(
    `Total Cost Adjusted` = `Total Cost`,
    `InDirect Cost Adjusted` = `InDirect Cost IC`,
    `Direct Cost Adjusted` = `Direct Cost IC`,
    `Total Cost IC Adjusted` = `Total Cost IC`)

data_other_years <- merged_unique %>%
  filter(`Fiscal Year` != 2024)

data_other_years <- data_other_years %>%
  mutate(
    `Total Cost Adjusted` = adjust_for_inflation(
      price = `Total Cost`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `InDirect Cost Adjusted` = adjust_for_inflation(
      price = `InDirect Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Direct Cost Adjusted` = adjust_for_inflation(
      price = `Direct Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Total Cost IC Adjusted` = adjust_for_inflation(
      price = `Total Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    )
  )

merged_unique <- bind_rows(data_2024, data_other_years)

merged_unique <- merged_unique %>%
  mutate(Activity_type = sub("([A-Za-z]+).*", "\\1", Activity))

# Adjust values for inflation for All Subspecialty Data ####

data_2024_subspecialties_new <- subspecialties_new %>%
  filter(`Fiscal Year` == 2024) %>%
  mutate(
    `Total Cost Adjusted` = `Total Cost`,
    `InDirect Cost Adjusted` = `InDirect Cost IC`,
    `Direct Cost Adjusted` = `Direct Cost IC`,
    `Total Cost IC Adjusted` = `Total Cost IC`)

data_other_years_subspecialties_new <- subspecialties_new %>%
  filter(`Fiscal Year` != 2024)

data_other_years_subspecialties_new <- data_other_years_subspecialties_new %>%
  mutate(
    `Total Cost Adjusted` = adjust_for_inflation(
      price = `Total Cost`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `InDirect Cost Adjusted` = adjust_for_inflation(
      price = `InDirect Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Direct Cost Adjusted` = adjust_for_inflation(
      price = `Direct Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Total Cost IC Adjusted` = adjust_for_inflation(
      price = `Total Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    )
  )

subspecialties_new <- bind_rows(data_2024_subspecialties_new, data_other_years_subspecialties_new)

subspecialties_new <- subspecialties_new %>%
  mutate(Activity_type = sub("([A-Za-z]+).*", "\\1", Activity))

#export tab spaced file of subspecialties_unique
write.table(subspecialties_unique, "subspecialties_unique.txt", sep = "\t", row.names = FALSE)

# Adjust values for inflation for 2021+ Subspecialty Data ####

data_2024_subspecialties_new_2021 <- subspecialties_new_2021 %>%
  filter(`Fiscal Year` == 2024) %>%
  mutate(
    `Total Cost Adjusted` = `Total Cost`,
    `InDirect Cost Adjusted` = `InDirect Cost IC`,
    `Direct Cost Adjusted` = `Direct Cost IC`,
    `Total Cost IC Adjusted` = `Total Cost IC`)

data_other_years_subspecialties_new_2021 <- subspecialties_new_2021 %>%
  filter(`Fiscal Year` != 2024)

data_other_years_subspecialties_new_2021 <- data_other_years_subspecialties_new_2021 %>%
  mutate(
    `Total Cost Adjusted` = adjust_for_inflation(
      price = `Total Cost`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `InDirect Cost Adjusted` = adjust_for_inflation(
      price = `InDirect Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Direct Cost Adjusted` = adjust_for_inflation(
      price = `Direct Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    ),
    `Total Cost IC Adjusted` = adjust_for_inflation(
      price = `Total Cost IC`,
      from_date = `Fiscal Year`,
      country = 'US',
      to_date = 2023
    )
  )

subspecialties_new_2021 <- bind_rows(data_2024_subspecialties_new_2021, data_other_years_subspecialties_new_2021)

subspecialties_new_2021 <- subspecialties_new_2021 %>%
  mutate(Activity_type = sub("([A-Za-z]+).*", "\\1", Activity))

# Department Filtering ####
clinical_filter <- c(
  "DERMATOLOGY", "EMERGENCY MEDICINE", "FAMILY MEDICINE", "INTERNAL MEDICINE/MEDICINE", 
  "MICROBIOLOGY/IMMUN/VIROLOGY", "NEUROLOGY", "NEUROSURGERY",
  "OBSTETRICS & GYNECOLOGY", "OPHTHALMOLOGY", "ORTHOPEDICS", "OTOLARYNGOLOGY", 
  "PATHOLOGY", "PEDIATRICS", "PHYSICAL MEDICINE & REHAB", "PLASTIC SURGERY", 
  "PSYCHIATRY", "RADIATION-DIAGNOSTIC/ONCOLOGY", "SURGERY", "UROLOGY"
)

surgical_filter <- c("NEUROSURGERY", "OBSTETRICS & GYNECOLOGY", 
                     "OPHTHALMOLOGY", "ORTHOPEDICS", "OTOLARYNGOLOGY",
                     "PLASTIC SURGERY", "SURGERY", "UROLOGY")

clinical_projects <- merged_unique %>%
  filter(Department %in% clinical_filter)

subspecialties_unique <- merged_unique %>%
  filter(Department %in% surgical_filter)

surgery_unique <- subspecialties_new %>%
  filter(Department == "SURGERY")

clinical_unique <- clinical_projects %>%
  distinct(`Application ID`, .keep_all = TRUE)

subspecialties_unique <- subspecialties_unique %>%
  distinct(`Application ID`, .keep_all = TRUE)

surgery_unique <- surgery_unique %>%
  distinct(`Application ID`, .keep_all = TRUE)

# Figure 1: Surgical Departments by Total Funding and Number of Grants ####

# Funging/Grant Numbers Summary ####
funding_summary <- merged_unique %>%
  mutate(
    category = case_when(
      Department %in% surgical_filter ~ "Surgical Departments",
      Department %in% clinical_filter ~ "Clinical (Non-surgical Departments)",
      TRUE ~ "Non-clinical Departments"
    )
  ) %>%
  group_by(category, Department) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),
    grant_applications = n_distinct(`Application ID`),
    .groups = "drop"
  )

# Overall Totals
overall_summary <- funding_summary %>%
  group_by(category) %>%
  summarize(
    total_funding = sum(total_funding),
    grant_applications = sum(grant_applications),
    .groups = "drop"
  )


# Funding Distribution Within Surgical Subspecialties
surgical_funding <- funding_summary %>%
  filter(category == "Surgical Departments") %>%
  dplyr::select(Department, total_funding, grant_applications)


overall_summary <- overall_summary %>%
  mutate(
    total_funding_millions = total_funding / 1e6,  # Convert to millions
    legend_label = paste0(category, ": $", round(total_funding_millions, 1), "M")  # Format for legend
  )



#     Figure 1a-1: Pie Chart ####
ggplot(overall_summary, aes(x = "", y = total_funding, fill = legend_label)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  scale_fill_manual(
    values = RColorBrewer::brewer.pal(n = nrow(overall_summary), name = "Dark2"),  # Custom colors
    name = "Funding Categories"  # Legend title
  ) +
  labs(
    title = NULL,
    y = NULL,
    x = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_blank(),
    axis.title.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10)
  )

#     Figure 1a-2: Bar Graph Distribution across subspecialties ####
ggplot(surgical_funding, aes(x = reorder(Department, total_funding), y = total_funding / 1e6, fill = Department)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::comma(total_funding / 1e6, suffix = "M")),  # Add labels in millions
            vjust = -0.5, size = 4) +  # Position labels above bars
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = NULL,
    x = NULL,
    y = "Total Funding (in Millions USD)"
  ) +
  scale_y_continuous(labels = scales::comma_format(suffix = "M")) +  # Format y-axis labels
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 0.87),
    panel.grid.major.x = element_blank(),  # Remove vertical gridlines
    panel.grid.minor.x = element_blank(),  # Remove minor vertical gridlines
    panel.grid.major.y = element_line(color = "gray80")  # Keep horizontal gridlines
  )

#     Figure 1b-1: Number of Grants Pie Chart ####
overall_summary <- overall_summary %>%
  mutate(
    legend_label = paste0(category, ": ", scales::comma(grant_applications), " grants")  # Format for legend
  )

ggplot(overall_summary, aes(x = "", y = grant_applications, fill = legend_label)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  scale_fill_manual(
    values = RColorBrewer::brewer.pal(n = nrow(overall_summary), name = "Dark2"),  # Custom colors
    name = "Grant Categories"  # Legend title
  ) +
  labs(
    title = NULL,
    y = NULL,
    x = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_blank(),
    axis.title.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10)
  )


#     Figure 1b-2: Bar Graph Distribution across subspecialties ####
ggplot(surgical_funding, aes(x = reorder(Department, grant_applications), y = grant_applications, fill = Department)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::comma(grant_applications)),  # Add labels for total grants
            vjust = -0.5, size = 4) +  # Position labels above bars
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = NULL,
    x = NULL,
    y = "Total Number of Grants Issued"
  ) +
  scale_y_continuous(labels = scales::comma_format()) +  # Format y-axis labels with commas
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 0.87),
    panel.grid.major.x = element_blank(),  # Remove vertical gridlines
    panel.grid.minor.x = element_blank(),  # Remove minor vertical gridlines
    panel.grid.major.y = element_line(color = "gray80")  # Keep horizontal gridlines
  )


# THIS SECTION IS FOR DEPARTMENTS ####
# Graph with total funding, and all subspecialties in one figure ####
# Load required libraries
library(dplyr)
library(lubridate)
library(tidyr)
library(purrr)
library(ggplot2)
library(scales)
library(mgcv)  # For GAMs

# Assuming subspecialties_unique is the starting dataset
subspecialties_unique_repo <- subspecialties_unique

# Step 1: Parse Dates and Trim Spaces
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

# Step 2: Expand to Months
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = floor_date(`Budget End Date`, "month")
  )

expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

# Step 3: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

# Step 4: Summarize Monthly Costs by Department and Fiscal Year
subspecialties_month_summary <- monthly_costs %>%
  mutate(
    fiscal_year = year(fiscal_months),
    fiscal_month = month(fiscal_months, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(Department, fiscal_year, fiscal_month) %>%
  summarize(
    total_cost = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

# Step 5: Prepare Data for Plotting and GAM Analysis
subspecialties_month_summary <- subspecialties_month_summary %>%
  mutate(
    fiscal_period = paste(fiscal_year, fiscal_month, sep = "-"),
    fiscal_date = as.Date(paste(fiscal_year, fiscal_month, "01", sep = "-"), "%Y-%b-%d")
  ) %>%
  filter(fiscal_year < 2025) %>%
  arrange(fiscal_year, fiscal_month)

# Convert fiscal_date to numeric for GAM fitting (days since origin)
subspecialties_month_summary <- subspecialties_month_summary %>%
  mutate(
    fiscal_date_numeric = as.numeric(fiscal_date - min(fiscal_date))
  )

# Summarize total funding across all departments and rename to "ALL SURGICAL DEPARTMENTS"
total_funding_summary <- subspecialties_month_summary %>%
  group_by(fiscal_date, fiscal_date_numeric) %>%
  summarize(
    total_cost = sum(total_cost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Department = "ALL SURGICAL DEPARTMENTS")

# Combine total funding with subspecialty data
combined_summary <- bind_rows(
  subspecialties_month_summary,
  total_funding_summary
) %>%
  mutate(
    total_cost_log = log(total_cost + 1),  # Add log-transformed cost for potential use
    Department = factor(Department, 
                        levels = c("ALL SURGICAL DEPARTMENTS", 
                                   setdiff(unique(Department), "ALL SURGICAL DEPARTMENTS")))
  )

# Step 6: Fit GAM Models and Calculate Inflection Points
gam_models_combined <- combined_summary %>%
  group_by(Department) %>%
  do({
    # Fit GAM model
    model <- gam(total_cost ~ s(fiscal_date_numeric, k = 6), 
                 family = gaussian(link = "identity"), data = .)
    
    # Predict over a fine grid
    time_points <- seq(min(.$fiscal_date_numeric), max(.$fiscal_date_numeric), length.out = 1000)
    gam_pred <- predict(model, newdata = data.frame(fiscal_date_numeric = time_points))
    
    # Calculate first and second derivatives numerically
    h <- diff(time_points)[1]
    first_deriv <- diff(gam_pred) / h
    second_deriv <- diff(first_deriv) / h
    
    # Find inflection points (where second derivative crosses zero)
    inflection_indices <- which(diff(sign(second_deriv)) != 0) + 1
    inflection_dates <- .$fiscal_date[1] + time_points[inflection_indices]
    
    tibble(
      Department = unique(.$Department),
      Inflection_Dates = list(as.Date(inflection_dates))
    )
  }) %>%
  ungroup()

# Print inflection points
cat("\nInflection Points by Department (using GAM):\n")
print(gam_models_combined)

# Step 7: Visualization with GAM Smoothing and Inflection Points
ggplot(combined_summary, aes(x = fiscal_date, y = total_cost / 1e6)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", 
              formula = y ~ s(x, k = 6), 
              family = gaussian(link = "identity"), 
              color = "blue") +
  geom_vline(data = gam_models_combined %>% unnest(Inflection_Dates), 
             aes(xintercept = Inflection_Dates), linetype = "dashed", color = "red") +
  facet_wrap(~ Department, scales = "free_y", ncol = 3) +
  labs(
    x = "Fiscal Date",
    y = "Monthly Funding (in Millions USD)",
    title = "Funding to Surgical Departments with GAM and Inflection Points"
  ) +
  scale_x_date(date_breaks = "3 years", date_labels = "%Y") +
  scale_y_continuous(labels = scales::number_format(scale = 1, suffix = "M"), 
                     limits = c(0, NA)) +  # Enforce non-negative y-axis
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Restore original data
subspecialties_unique <- subspecialties_unique_repo

# save the plot
# ggsave("funding_by_department_gam.png", width = 12, height = 8, dpi = 300)




# Run 2 ####
# Load required libraries
library(dplyr)
library(lubridate)
library(tidyr)
library(purrr)
library(ggplot2)
library(scales)
library(mgcv)  # For GAMs

# Assuming subspecialties_unique and merged_unique are the starting datasets
subspecialties_unique_repo <- subspecialties_unique
merged_unique_repo <- merged_unique  # Assuming this is available

# Define clinical departments from your original script
clinical_filter <- c(
  "DERMATOLOGY", "EMERGENCY MEDICINE", "FAMILY MEDICINE", "INTERNAL MEDICINE/MEDICINE", 
  "MICROBIOLOGY/IMMUN/VIROLOGY", "NEUROLOGY", "NEUROSURGERY",
  "OBSTETRICS & GYNECOLOGY", "OPHTHALMOLOGY", "ORTHOPEDICS", "OTOLARYNGOLOGY", 
  "PATHOLOGY", "PEDIATRICS", "PHYSICAL MEDICINE & REHAB", "PLASTIC SURGERY", 
  "PSYCHIATRY", "RADIATION-DIAGNOSTIC/ONCOLOGY", "SURGERY", "UROLOGY"
)

# Step 1: Parse Dates and Trim Spaces for subspecialties_unique
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

# Step 1b: Parse Dates and Trim Spaces for merged_unique
merged_unique <- merged_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

# Step 2: Expand to Months
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = floor_date(`Budget End Date`, "month")
  )

expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

merged_unique <- merged_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = floor_date(`Budget End Date`, "month")
  )

expand_fiscal_months_all <- merged_unique %>%
  mutate(
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

# Step 3: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

monthly_costs_all <- expand_fiscal_months_all %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

# Step 4: Summarize Monthly Costs by Department and Fiscal Year
subspecialties_month_summary <- monthly_costs %>%
  mutate(
    fiscal_year = year(fiscal_months),
    fiscal_month = month(fiscal_months, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(Department, fiscal_year, fiscal_month) %>%
  summarize(
    total_cost = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

all_departments_summary <- monthly_costs_all %>%
  mutate(
    fiscal_year = year(fiscal_months),
    fiscal_month = month(fiscal_months, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(Department, fiscal_year, fiscal_month) %>%
  summarize(
    total_cost = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

# Step 5: Prepare Data for Plotting and GAM Analysis
subspecialties_month_summary <- subspecialties_month_summary %>%
  mutate(
    fiscal_period = paste(fiscal_year, fiscal_month, sep = "-"),
    fiscal_date = as.Date(paste(fiscal_year, fiscal_month, "01", sep = "-"), "%Y-%b-%d")
  ) %>%
  filter(fiscal_year < 2025) %>%
  arrange(fiscal_year, fiscal_month) %>%
  mutate(
    fiscal_date_numeric = as.numeric(fiscal_date - min(fiscal_date))
  )

all_departments_summary <- all_departments_summary %>%
  mutate(
    fiscal_period = paste(fiscal_year, fiscal_month, sep = "-"),
    fiscal_date = as.Date(paste(fiscal_year, fiscal_month, "01", sep = "-"), "%Y-%b-%d")
  ) %>%
  filter(fiscal_year < 2025) %>%
  arrange(fiscal_year, fiscal_month) %>%
  mutate(
    fiscal_date_numeric = as.numeric(fiscal_date - min(fiscal_date))
  )

# Summarize total funding across all surgical departments as "ALL SURGICAL DEPARTMENTS"
total_surgical_funding <- subspecialties_month_summary %>%
  group_by(fiscal_date, fiscal_date_numeric) %>%
  summarize(
    total_cost = sum(total_cost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Department = "ALL SURGICAL DEPARTMENTS")

# Summarize total funding across all data as "ALL FUNDING" from merged_unique
all_funding_summary <- all_departments_summary %>%
  group_by(fiscal_date, fiscal_date_numeric) %>%
  summarize(
    total_cost = sum(total_cost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Department = "ALL FUNDING")

# Summarize clinical departments funding
clinical_funding <- all_departments_summary %>%
  filter(Department %in% clinical_filter) %>%
  group_by(fiscal_date, fiscal_date_numeric) %>%
  summarize(
    total_cost = sum(total_cost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Department = "CLINICAL DEPARTMENTS")

# Summarize non-clinical departments funding
non_clinical_funding <- all_departments_summary %>%
  filter(!Department %in% clinical_filter) %>%
  group_by(fiscal_date, fiscal_date_numeric) %>%
  summarize(
    total_cost = sum(total_cost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Department = "NON-CLINICAL DEPARTMENTS")

# Combine all funding categories and subspecialty data
combined_summary <- bind_rows(
  all_funding_summary,
  clinical_funding,
  non_clinical_funding,
  total_surgical_funding,
  subspecialties_month_summary
) %>%
  mutate(
    total_cost_log = log(total_cost + 1),  # Add log-transformed cost for potential use
    Department = factor(Department, 
                        levels = c("ALL FUNDING", "CLINICAL DEPARTMENTS", "NON-CLINICAL DEPARTMENTS", 
                                   "ALL SURGICAL DEPARTMENTS", 
                                   setdiff(unique(Department), 
                                           c("ALL FUNDING", "CLINICAL DEPARTMENTS", "NON-CLINICAL DEPARTMENTS", 
                                             "ALL SURGICAL DEPARTMENTS"))))
  )

# Check combined_summary
print("combined_summary summary:")
print(summary(combined_summary))
print("Unique departments:")
print(unique(combined_summary$Department))

# Step 6: Fit GAM Models and Calculate Inflection Points with Years
gam_models_combined <- combined_summary %>%
  group_by(Department) %>%
  do({
    # Fit GAM model
    model <- gam(total_cost ~ s(fiscal_date_numeric, k = 6), 
                 family = gaussian(link = "identity"), data = .)
    
    # Predict over a fine grid, capped at max data date
    max_date_numeric <- max(.$fiscal_date_numeric)
    time_points <- seq(min(.$fiscal_date_numeric), max_date_numeric, length.out = 1000)
    gam_pred <- predict(model, newdata = data.frame(fiscal_date_numeric = time_points))
    
    # Calculate first and second derivatives numerically
    h <- diff(time_points)[1]
    first_deriv <- diff(gam_pred) / h
    second_deriv <- diff(first_deriv) / h
    
    # Find inflection points (where second derivative crosses zero)
    inflection_indices <- which(diff(sign(second_deriv)) != 0) + 1
    inflection_dates <- .$fiscal_date[1] + time_points[inflection_indices]
    
    # Filter inflection dates to ensure they’re within the data range
    inflection_dates <- inflection_dates[inflection_dates <= max(.$fiscal_date)]
    
    # Extract years from inflection dates
    inflection_years <- format(as.Date(inflection_dates), "%Y")
    
    # Calculate max funding per department for text positioning
    max_funding <- max(.$total_cost / 1e6, na.rm = TRUE)
    
    tibble(
      Department = unique(.$Department),
      Inflection_Dates = list(as.Date(inflection_dates)),
      Inflection_Years = list(inflection_years),
      Max_Funding = max_funding
    )
  }) %>%
  ungroup()

# Prepare inflection data for plotting
inflection_data <- gam_models_combined %>%
  unnest(cols = c(Inflection_Dates, Inflection_Years), names_sep = "_") %>%
  mutate(Inflection_Years = as.character(Inflection_Years))

# Step 7: Visualization with GAM Smoothing, Inflection Points, and Year Labels
p <- ggplot(combined_summary, aes(x = fiscal_date, y = total_cost / 1e6)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", 
              formula = y ~ s(x, k = 6), 
              family = gaussian(link = "identity"), 
              color = "blue") +
  geom_vline(data = inflection_data, 
             aes(xintercept = Inflection_Dates), linetype = "dashed", color = "red") +
  geom_text(data = inflection_data, 
            aes(x = Inflection_Dates, 
                y = Max_Funding * 0.9,  # Use per-department max funding
                label = Inflection_Years), 
            color = "black", size = 3, angle = 90, vjust = -0.5) +
  facet_wrap(~ Department, scales = "free_y", ncol = 3) +
  labs(
    x = "Fiscal Date",
    y = "Monthly Funding (in Millions USD)",
    title = "Funding to Departments with GAM and Inflection Points"
  ) +
  scale_x_date(date_breaks = "3 years", 
               date_labels = "%Y", 
               limits = c(min(combined_summary$fiscal_date, na.rm = TRUE), 
                          as.Date("2024-12-31"))) +  # Cap x-axis at 2024
  scale_y_continuous(labels = scales::number_format(scale = 1, suffix = "M"), 
                     limits = c(0, NA)) +  # Enforce non-negative y-axis
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Display the plot
print(p)

# Restore original data
subspecialties_unique <- subspecialties_unique_repo
merged_unique <- merged_unique_repo

# Save the plot
# ggsave("funding_by_department_gam.png", plot = p, width = 12, height = 10, dpi = 300)



# ####
# ####
# Figure 2: Grants and Funding Issued by Institutions ####
#     Funding Source by Total Grant Funding####
subspecialties_ic_cost <- subspecialties_unique %>%
  group_by(`Administering IC`) %>%
  summarize(
    count = n(),
    total_cost = sum(`Total Cost Adjusted`, na.rm = TRUE)
  ) %>%
  arrange(desc(count))

total_cost_subspecialties <- sum(subspecialties_ic_cost$total_cost, na.rm = TRUE)

subspecialties_ic_cost <- subspecialties_ic_cost %>%
  mutate(percent_total_cost = (total_cost / total_cost_subspecialties) * 100)

# 1. Graph: Funding Source by Total Grant Funding
ggplot(subspecialties_ic_cost, aes(x = reorder(`Administering IC`, -total_cost), y = total_cost / 1e6)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  geom_text(aes(label = paste0(round(total_cost / 1e6, 1), "M")), vjust = -0.5, size = 3) +
  labs(
    title = NULL,
    x = NULL,
    y = "Total Grant Funding (in Millions USD)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.major.x = element_blank(),  # Remove major x-axis gridlines
    panel.grid.minor.x = element_blank()   # Remove minor x-axis gridlines
  )



#     Funding Source by Number of Grants####
subspecialties_ic_count <- subspecialties_unique %>%
  group_by(`Administering IC`) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

# 2. Graph: Funding Source by Number of Grants
ggplot(subspecialties_ic_count, aes(x = reorder(`Administering IC`, -count), y = count)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  geom_text(aes(label = count), vjust = -0.5, size = 3) +
  labs(
    title = NULL,
    x = NULL,
    y = "Number of Grants"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.major.x = element_blank(),  # Remove major x-axis gridlines
    panel.grid.minor.x = element_blank()   # Remove minor x-axis gridlines
  )

#     Table with Funding Source Data ####
# Assuming subspecialties_ic_cost is already created from your code
# If not, here's the data preparation again for reference:
subspecialties_ic_cost <- subspecialties_unique %>%
  group_by(`Administering IC`) %>%
  summarize(
    count = n(),
    total_cost = sum(`Total Cost Adjusted`, na.rm = TRUE)
  ) %>%
  arrange(desc(count))

total_cost_subspecialties <- sum(subspecialties_ic_cost$total_cost, na.rm = TRUE)

subspecialties_ic_cost <- subspecialties_ic_cost %>%
  mutate(
    total_cost = total_cost / 1e6,  # Convert to millions USD
    percent_total_cost = (total_cost / (total_cost_subspecialties / 1e6)) * 100  # Adjust for millions
  )

# Create the table with flextable
funding_table <- flextable(subspecialties_ic_cost) %>%
  set_header_labels(
    `Administering IC` = "Funding Source",
    count = "Number of Grants",
    total_cost = "Total Funding (Millions USD)",
    percent_total_cost = "Percent of Total Funding (%)"
  ) %>%
  colformat_double(
    j = "total_cost",
    digits = 1
  ) %>%
  colformat_double(
    j = "percent_total_cost",
    digits = 1
  ) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 5: Funding Source by Total Grant Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Total funding is in millions of USD, adjusted for inflation."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Print the table
print(funding_table)

# Export as Word document
save_as_docx(funding_table, path = "funding_source_summary.docx")

# ####
# ####
# Figure 3: Geospatial Distribution of Funding Across USA ####
#     US Heatmap of AI Funding in All Subspecialties ####
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)

# Step 1: Aggregate Funding by Longitude and Latitude
heatmap_data_all <- merged_unique %>%
  group_by(Longitude, Latitude) %>%
  summarize(total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE), .groups = "drop") %>%
  filter(
    !is.na(Longitude) & !is.na(Latitude),  # Remove missing coordinates
    Longitude >= -125 & Longitude <= -66,  # Continental U.S. longitude range
    Latitude >= 25 & Latitude <= 50        # Continental U.S. latitude range
  ) %>%
  mutate(total_funding_millions = total_funding / 1e6)  # Convert to millions

# Step 2: Base Map Data
us_map <- map_data("state")

# Step 3: Create the Geospatial Heatmap
ggplot() +
  # Add base map
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "gray95", color = "white") +
  # Add funding points
  geom_point(data = heatmap_data_all, aes(x = Longitude, y = Latitude, size = total_funding_millions, color = total_funding_millions), alpha = 0.8) +
  # Color gradient for funding levels
  scale_color_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = NULL
  ) +
  # Adjust point size based on funding levels
  scale_size_continuous(
    range = c(1, 12),
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = "Funding (Millions USD)"
  ) +
  # Add labels and customize aesthetics
  labs(
    title = NULL,
    caption = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),  # Remove axis titles
    axis.text = element_blank(),  # Remove axis labels
    axis.ticks = element_blank(),  # Remove axis ticks
    panel.grid = element_blank()  # Remove grid lines
  )

#     US Heatmap of AI Funding in Clinical Subspecialties ####
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)

# Step 1: Aggregate Funding by Longitude and Latitude
heatmap_data_clinical <- clinical_unique %>%
  group_by(Longitude, Latitude) %>%
  summarize(total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE), .groups = "drop") %>%
  filter(
    !is.na(Longitude) & !is.na(Latitude),  # Remove missing coordinates
    Longitude >= -125 & Longitude <= -66,  # Continental U.S. longitude range
    Latitude >= 25 & Latitude <= 50        # Continental U.S. latitude range
  ) %>%
  mutate(total_funding_millions = total_funding / 1e6)  # Convert to millions

# Step 2: Base Map Data
us_map <- map_data("state")

# Step 3: Create the Geospatial Heatmap
ggplot() +
  # Add base map
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "gray95", color = "white") +
  # Add funding points
  geom_point(data = heatmap_data_clinical, aes(x = Longitude, y = Latitude, size = total_funding_millions, color = total_funding_millions), alpha = 0.8) +
  # Color gradient for funding levels
  scale_color_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = NULL
  ) +
  # Adjust point size based on funding levels
  scale_size_continuous(
    range = c(1, 12),
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = "Funding (Millions USD)"
  ) +
  # Add labels and customize aesthetics
  labs(
    title = NULL,
    caption = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),  # Remove axis titles
    axis.text = element_blank(),  # Remove axis labels
    axis.ticks = element_blank(),  # Remove axis ticks
    panel.grid = element_blank()  # Remove grid lines
  )

#     US Heatmap of AI Funding in Surgical Subspecialties ####
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)

# Step 1: Aggregate Funding by Longitude and Latitude
heatmap_data <- subspecialties_unique %>%
  group_by(Longitude, Latitude) %>%
  summarize(total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE), .groups = "drop") %>%
  filter(
    !is.na(Longitude) & !is.na(Latitude),  # Remove missing coordinates
    Longitude >= -125 & Longitude <= -66,  # Continental U.S. longitude range
    Latitude >= 25 & Latitude <= 50        # Continental U.S. latitude range
  ) %>%
  mutate(total_funding_millions = total_funding / 1e6)  # Convert to millions

# Step 2: Base Map Data
us_map <- map_data("state")

# Step 3: Create the Geospatial Heatmap
ggplot() +
  # Add base map
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "gray95", color = "white") +
  # Add funding points
  geom_point(data = heatmap_data, aes(x = Longitude, y = Latitude, size = total_funding_millions, color = total_funding_millions), alpha = 0.8) +
  # Color gradient for funding levels
  scale_color_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = NULL
  ) +
  # Adjust point size based on funding levels
  scale_size_continuous(
    range = c(1, 12),
    labels = scales::number_format(scale = 1, suffix = "M"),
    name = "Funding (Millions USD)"
  ) +
  # Add labels and customize aesthetics
  labs(
    title = NULL,
    caption = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),  # Remove axis titles
    axis.text = element_blank(),  # Remove axis labels
    axis.ticks = element_blank(),  # Remove axis ticks
    panel.grid = element_blank()  # Remove grid lines
  )


#     US Heatmap of AI Funding in Surgical Subspecialties - Population Adjusted by State ####

# Load required libraries
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)
library(fredr)
library(lubridate)
library(stringr)
library(purrr)
library(flextable)
library(FSA)  # For Dunn's test

# Set FRED API Key
fredr_set_key("b83022cf879e231a7bf17d2440daabcc")

subspecialties_unique_repo <- subspecialties_unique

# Define state codes and FIPS
state_codes <- c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY")
fips_codes <- c("01", "02", "04", "05", "06", "08", "09", "10", "11", "12", "13", "15", "16", "17", "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "44", "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56")

# Define U.S. Census Bureau regions
regions <- data.frame(
  state_abbr = state_codes,
  region = c(
    "South", "West", "West", "South", "West", "West", "Northeast", "South", "South", "South", "South", "West", "West", "Midwest", "Midwest", "Midwest", "Midwest", "South", "South", "Northeast", "South", "Northeast", "Midwest", "Midwest", "South", "Midwest", "West", "Midwest", "West", "Northeast", "Northeast", "West", "Northeast", "South", "Midwest", "Midwest", "South", "West", "Northeast", "Northeast", "South", "Midwest", "South", "South", "West", "Northeast", "South", "West", "Northeast", "South", "West"
  ),
  stringsAsFactors = FALSE
)

# Step 1: Fetch State Population Estimates (1994-2024) via FRED API
pop_data <- map_df(seq_along(state_codes), ~{
  series_id <- paste0(state_codes[.x], "POP")
  fredr_series_observations(series_id) %>%
    mutate(
      fips = fips_codes[.x],
      state_abbr = state_codes[.x],
      year = as.integer(format(date, "%Y")),
      population = as.numeric(value) * 1000
    ) %>%
    dplyr::select(fips, state_abbr, year, population) %>%
    filter(year >= 1994 & year <= 2024)
}) %>%
  filter(!is.na(population) & population > 0)

# Aggregate population by state (mean over 1994-2024)
pop_data_agg <- pop_data %>%
  group_by(state_abbr) %>%
  summarize(
    avg_population = mean(population, na.rm = TRUE),
    .groups = "drop"
  )

print("Aggregated population data summary:")
print(head(pop_data_agg))

# Step 2: Parse Dates and Trim Spaces
subspecialties_unique_repo <- subspecialties_unique  # Preserve original data
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

print("After parsing and filtering, dimensions and date ranges:")
print(dim(subspecialties_unique))
print(range(subspecialties_unique$`Budget Start Date`, na.rm = TRUE))
print(range(subspecialties_unique$`Budget End Date`, na.rm = TRUE))

# Step 3: Expand to Months and Cap at 2024
expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = pmin(floor_date(`Budget End Date`, "month"), as.Date("2024-12-31")),
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

print("Expanded fiscal months, unique years:")
print(unique(year(expand_fiscal_months$fiscal_months)))

# Step 4: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

# Step 5: Aggregate to Total Costs by State
total_costs <- monthly_costs %>%
  group_by(`Organization State`) %>%
  summarize(
    total_funding = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

# Step 6: Normalize by Aggregated Population (in Thousands of Dollars per 100k)
heatmap_data <- total_costs %>%
  left_join(pop_data_agg, by = c("Organization State" = "state_abbr")) %>%
  mutate(
    funding_per_100k = (total_funding / avg_population) * 100000 / 1000
  ) %>%
  filter(!is.na(funding_per_100k))

# Step 7: Add Region Information
heatmap_data_with_regions <- heatmap_data %>%
  left_join(regions, by = c("Organization State" = "state_abbr"))

# Step 8: Calculate Region Summary with Requested Metrics
region_summary <- heatmap_data_with_regions %>%
  group_by(region) %>%
  summarize(
    Number_of_States = n(),
    Total_Funding = sum(total_funding, na.rm = TRUE),
    Average_Population = mean(avg_population, na.rm = TRUE),
    Avg_Funding_per_100k = mean(funding_per_100k, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Total_Funding_Millions = Total_Funding / 1e6,
    Average_Population_Millions = Average_Population / 1e6,
    Avg_Funding_per_100k = round(Avg_Funding_per_100k, 2)
  )

print("Region summary:")
print(region_summary)

# Step 9: Non-Parametric Statistical Comparisons with Publication-Ready Tables
# Kruskal-Wallis test for overall differences
kruskal_result <- kruskal.test(funding_per_100k ~ region, data = heatmap_data_with_regions)
kruskal_p <- round(kruskal_result$p.value, 4)

# Pairwise Dunn's test with Bonferroni correction
dunn_result <- dunnTest(funding_per_100k ~ region, data = heatmap_data_with_regions, method = "bonferroni")
pairwise_pvalues <- dunn_result$res %>%
  as.data.frame() %>%
  mutate(
    `Region 1` = sub(" - .*", "", Comparison),
    `Region 2` = sub(".* - ", "", Comparison),
    `P-Value (Unadjusted)` = round(P.unadj, 4),
    `P-Value (Adjusted)` = round(P.adj, 4)
  ) %>%
  dplyr::select(`Region 1`, `Region 2`, `P-Value (Unadjusted)`, `P-Value (Adjusted)`)

# Create Publication-Ready Tables
# Region Summary Table with Kruskal-Wallis in Caption
table_data <- region_summary %>%
  dplyr::select(
    Region = region,
    `Number of States` = Number_of_States,
    `Total Funding (Millions USD)` = Total_Funding_Millions,
    `Average Population (Millions)` = Average_Population_Millions,
    `Average Funding per 100k (Thousands USD)` = Avg_Funding_per_100k
  ) %>%
  mutate(
    `Total Funding (Millions USD)` = round(`Total Funding (Millions USD)`, 2),
    `Average Population (Millions)` = round(`Average Population (Millions)`, 2)
  )

region_table <- flextable(table_data) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 1: Regional Summary of AI Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = paste("Note: Total funding is in millions of USD, average population is in millions, ",
                   "and average funding per 100k is in thousands of USD per 100,000 people. ",
                   "Kruskal-Wallis test p-value = ", kruskal_p, ".")
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Pairwise Comparisons Table
pvalue_table <- flextable(pairwise_pvalues) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 2: Pairwise Comparisons of AI Funding per 100k Across Regions (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Pairwise p-values from Dunn's test with Bonferroni correction."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Print tables
print(region_table)
print(pvalue_table)

# Step 10: Create the Single Choropleth Map
us_map <- map_data("state") %>%
  left_join(state_map, by = "region")

map_data_full <- us_map %>%
  left_join(heatmap_data, by = c("state_abbr" = "Organization State"))

ggplot(data = map_data_full, aes(x = long, y = lat, group = group, fill = funding_per_100k)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1),
    name = "Cumulative Funding\n(Thousands of Dollars per 100k People)",
    na.value = "gray95"
  ) +
  labs(
    title = "AI Funding in Surgical Subspecialties by State and Population",
    caption = "Cumulative funding normalized by average state population (1994-2024) from FRED"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  ) +
  coord_map()

save_as_docx(region_table, path = "region_summary.docx")
save_as_docx(pvalue_table, path = "pairwise_pvalues.docx")

# Restore original data
subspecialties_unique <- subspecialties_unique_repo


#     Use this for Tables with (0 value for NA) ####
# Load required libraries
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)
library(fredr)
library(lubridate)
library(stringr)
library(purrr)
library(flextable)
library(FSA)  # For Dunn's test

# Set FRED API Key
fredr_set_key("b83022cf879e231a7bf17d2440daabcc")

# Define state codes and FIPS
state_codes <- c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY")
fips_codes <- c("01", "02", "04", "05", "06", "08", "09", "10", "11", "12", "13", "15", "16", "17", "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "44", "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56")

# Define U.S. Census Bureau regions and sub-regions
regions <- data.frame(
  state_abbr = state_codes,
  region = c("South", "West", "West", "South", "West", "West", "Northeast", "South", "South", "South", "South", "West", "West", "Midwest", "Midwest", "Midwest", "Midwest", "South", "South", "Northeast", "South", "Northeast", "Midwest", "Midwest", "South", "Midwest", "West", "Midwest", "West", "Northeast", "Northeast", "West", "Northeast", "South", "Midwest", "Midwest", "South", "West", "Northeast", "Northeast", "South", "Midwest", "South", "South", "West", "Northeast", "South", "West", "Northeast", "South", "West"),
  sub_region = c("East South Central", "Pacific", "Mountain", "West South Central", "Pacific", "Mountain", "New England", "South Atlantic", "South Atlantic", "South Atlantic", "South Atlantic", "Pacific", "Mountain", "East North Central", "East North Central", "West North Central", "West North Central", "East South Central", "West South Central", "New England", "South Atlantic", "New England", "East North Central", "West North Central", "East South Central", "West North Central", "Mountain", "West North Central", "Mountain", "New England", "Middle Atlantic", "Mountain", "Middle Atlantic", "South Atlantic", "West North Central", "East North Central", "West South Central", "Pacific", "Middle Atlantic", "New England", "South Atlantic", "West North Central", "East South Central", "West South Central", "Mountain", "New England", "South Atlantic", "Pacific", "New England", "South Atlantic", "Pacific"),
  stringsAsFactors = FALSE
)

# Step 1: Fetch State Population Estimates (1994-2024) via FRED API
pop_data <- map_df(seq_along(state_codes), ~{
  series_id <- paste0(state_codes[.x], "POP")
  fredr_series_observations(series_id) %>%
    mutate(
      fips = fips_codes[.x],
      state_abbr = state_codes[.x],
      year = as.integer(format(date, "%Y")),
      population = as.numeric(value) * 1000
    ) %>%
    dplyr::select(fips, state_abbr, year, population) %>%
    filter(year >= 1994 & year <= 2024)
}) %>%
  filter(!is.na(population) & population > 0)

# Aggregate population by state (mean over 1994-2024)
pop_data_agg <- pop_data %>%
  group_by(state_abbr) %>%
  summarize(
    avg_population = mean(population, na.rm = TRUE),
    .groups = "drop"
  )

print("Aggregated population data summary:")
print(head(pop_data_agg))

# Step 2: Parse Dates and Trim Spaces
subspecialties_unique_repo <- subspecialties_unique  # Preserve original data
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

print("After parsing and filtering, dimensions and date ranges:")
print(dim(subspecialties_unique))
print(range(subspecialties_unique$`Budget Start Date`, na.rm = TRUE))
print(range(subspecialties_unique$`Budget End Date`, na.rm = TRUE))

# Step 3: Expand to Months and Cap at 2024
expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = pmin(floor_date(`Budget End Date`, "month"), as.Date("2024-12-31")),
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

print("Expanded fiscal months, unique years:")
print(unique(year(expand_fiscal_months$fiscal_months)))

# Step 4: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

# Step 5: Aggregate to Total Costs by State
total_costs <- monthly_costs %>%
  group_by(`Organization State`) %>%
  summarize(
    total_funding = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

# Step 6: Normalize by Aggregated Population (State-Level, for Map)
# Start with all states from regions and left-join funding and population data
all_states <- regions  # Base dataset with all 51 states/DC
heatmap_data <- all_states %>%
  left_join(pop_data_agg, by = "state_abbr") %>%
  left_join(total_costs, by = c("state_abbr" = "Organization State")) %>%
  mutate(
    total_funding = replace_na(total_funding, 0),  # Fill NA funding with 0
    funding_per_100k = case_when(
      is.na(avg_population) | avg_population <= 0 ~ 0,  # Handle NA or zero population
      TRUE ~ (total_funding / avg_population) * 100000 / 1000  # State-level for map
    )
  )

# Verify state count
print("Number of states in heatmap_data:")
print(nrow(heatmap_data))

# Step 7: Add Region and Sub-Region Information (already included in all_states)

# Step 8: Calculate Summaries and Statistical Comparisons
# Region Summary with Region-Level Normalization
region_summary <- heatmap_data %>%
  group_by(region) %>%
  summarize(
    Number_of_States = n(),
    Total_Funding = sum(total_funding, na.rm = TRUE),
    Total_Population = sum(avg_population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Funding_per_100k = (Total_Funding / Total_Population) * 100000 / 1000,  # Region-level normalization
    Total_Funding_Millions = Total_Funding / 1e6,
    Total_Population_Millions = Total_Population / 1e6,
    Funding_per_100k = round(Funding_per_100k, 2)
  )

# Sub-Region Summary with Sub-Region-Level Normalization
subregion_summary <- heatmap_data %>%
  group_by(sub_region) %>%
  summarize(
    Number_of_States = n(),
    Total_Funding = sum(total_funding, na.rm = TRUE),
    Total_Population = sum(avg_population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Funding_per_100k = (Total_Funding / Total_Population) * 100000 / 1000,  # Sub-region-level normalization
    Total_Funding_Millions = Total_Funding / 1e6,
    Total_Population_Millions = Total_Population / 1e6,
    Funding_per_100k = round(Funding_per_100k, 2)
  )

print("Region summary:")
print(region_summary)
print("Sub-region summary:")
print(subregion_summary)

# Step 9: Non-Parametric Statistical Comparisons with Publication-Ready Tables
# Clean data for statistical tests
heatmap_data_clean <- heatmap_data %>%
  filter(!is.na(funding_per_100k)) %>%
  mutate(
    region = as.factor(region),
    sub_region = as.factor(sub_region)
  )

# Region-Level Kruskal-Wallis Test
kruskal_result_region <- kruskal.test(funding_per_100k ~ region, data = heatmap_data_clean)
kruskal_p_region <- round(kruskal_result_region$p.value, 4)

# Sub-Region-Level Kruskal-Wallis Test
kruskal_result_subregion <- kruskal.test(funding_per_100k ~ sub_region, data = heatmap_data_clean)
kruskal_p_subregion <- round(kruskal_result_subregion$p.value, 4)

# Region Pairwise Dunn's Test
dunn_result_region <- dunnTest(funding_per_100k ~ region, data = heatmap_data_clean, method = "bonferroni")
pairwise_pvalues_region <- dunn_result_region$res %>%
  as.data.frame() %>%
  mutate(
    `Region 1` = sub(" - .*", "", Comparison),
    `Region 2` = sub(".* - ", "", Comparison),
    `P-Value (Unadjusted)` = round(P.unadj, 4),
    `P-Value (Adjusted)` = round(P.adj, 4)
  ) %>%
  dplyr::select(`Region 1`, `Region 2`, `P-Value (Unadjusted)`, `P-Value (Adjusted)`)

# Sub-Region Pairwise Dunn's Test
dunn_result_subregion <- dunnTest(funding_per_100k ~ sub_region, data = heatmap_data_clean, method = "bonferroni")
pairwise_pvalues_subregion <- dunn_result_subregion$res %>%
  as.data.frame() %>%
  mutate(
    `Sub-Region 1` = sub(" - .*", "", Comparison),
    `Sub-Region 2` = sub(".* - ", "", Comparison),
    `P-Value (Unadjusted)` = round(P.unadj, 4),
    `P-Value (Adjusted)` = round(P.adj, 4)
  ) %>%
  dplyr::select(`Sub-Region 1`, `Sub-Region 2`, `P-Value (Unadjusted)`, `P-Value (Adjusted)`)

# Create Publication-Ready Tables
# Table 1: Region Summary
table_data_region <- region_summary %>%
  dplyr::select(
    Region = region,
    `Number of States` = Number_of_States,
    `Total Funding (Millions USD)` = Total_Funding_Millions,
    `Total Population (Millions)` = Total_Population_Millions,
    `Funding per 100k (Thousands USD)` = Funding_per_100k
  ) %>%
  mutate(
    `Total Funding (Millions USD)` = round(`Total Funding (Millions USD)`, 2),
    `Total Population (Millions)` = round(`Total Population (Millions)`, 2)
  )

region_table <- flextable(table_data_region) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 1: Regional Summary of AI Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = paste("Note: Total funding is in millions of USD, total population is the sum across states in millions, ",
                   "and funding per 100k is in thousands of USD per 100,000 people for the region. ",
                   "Kruskal-Wallis test p-value = ", kruskal_p_region, ".")
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 2: Region Pairwise Comparisons
pvalue_table_region <- flextable(pairwise_pvalues_region) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 2: Pairwise Comparisons of AI Funding per 100k Across Regions (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Pairwise p-values from Dunn's test with Bonferroni correction."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 3: Sub-Region Summary
table_data_subregion <- subregion_summary %>%
  dplyr::select(
    `Sub-Region` = sub_region,
    `Number of States` = Number_of_States,
    `Total Funding (Millions USD)` = Total_Funding_Millions,
    `Total Population (Millions)` = Total_Population_Millions,
    `Funding per 100k (Thousands USD)` = Funding_per_100k
  ) %>%
  mutate(
    `Total Funding (Millions USD)` = round(`Total Funding (Millions USD)`, 2),
    `Total Population (Millions)` = round(`Total Population (Millions)`, 2)
  )

subregion_table <- flextable(table_data_subregion) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 3: Sub-Regional Summary of AI Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = paste("Note: Total funding is in millions of USD, total population is the sum across states in millions, ",
                   "and funding per 100k is in thousands of USD per 100,000 people for the sub-region. ",
                   "Kruskal-Wallis test p-value = ", kruskal_p_subregion, ".")
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 4: Sub-Region Pairwise Comparisons
pvalue_table_subregion <- flextable(pairwise_pvalues_subregion) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 4: Pairwise Comparisons of AI Funding per 100k Across Sub-Regions (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Pairwise p-values from Dunn's test with Bonferroni correction."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Print tables
print(region_table)
print(pvalue_table_region)
print(subregion_table)
print(pvalue_table_subregion)

# Step 10: Create the Single Choropleth Map
state_map <- data.frame(
  state_abbr = state_codes,
  region = tolower(state.name[match(state_codes, state.abb)]),
  stringsAsFactors = FALSE
)

us_map <- map_data("state") %>%
  left_join(state_map, by = "region")

map_data_full <- us_map %>%
  left_join(heatmap_data, by = c("state_abbr" = "state_abbr"))

ggplot(data = map_data_full, aes(x = long, y = lat, group = group, fill = funding_per_100k)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1),
    name = "Cumulative Funding\n(Thousands of Dollars per 100k People)",
    na.value = "gray95"
  ) +
  labs(
    title = "AI Funding in Surgical Subspecialties by State and Population",
    caption = "Cumulative funding normalized by average state population (1994-2024) from FRED"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  ) +
  coord_map()

# Restore original data
subspecialties_unique <- subspecialties_unique_repo

# Save the data
save_as_docx(region_table, path = "region_summary.docx")
save_as_docx(pvalue_table_region, path = "region_pairwise_pvalues.docx")
save_as_docx(subregion_table, path = "subregion_summary.docx")
save_as_docx(pvalue_table_subregion, path = "subregion_pairwise_pvalues.docx")

# Tables and Graph with 0 value for NA ####
# Load required libraries
library(dplyr)
library(ggplot2)
library(maps)
library(viridis)
library(fredr)
library(lubridate)
library(stringr)
library(purrr)
library(flextable)
library(FSA)  # For Dunn's test

# Set FRED API Key
fredr_set_key("b83022cf879e231a7bf17d2440daabcc")

# Define state codes and FIPS
state_codes <- c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY")
fips_codes <- c("01", "02", "04", "05", "06", "08", "09", "10", "11", "12", "13", "15", "16", "17", "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "44", "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56")

# Define U.S. Census Bureau regions and sub-regions
regions <- data.frame(
  state_abbr = state_codes,
  region = c("South", "West", "West", "South", "West", "West", "Northeast", "South", "South", "South", "South", "West", "West", "Midwest", "Midwest", "Midwest", "Midwest", "South", "South", "Northeast", "South", "Northeast", "Midwest", "Midwest", "South", "Midwest", "West", "Midwest", "West", "Northeast", "Northeast", "West", "Northeast", "South", "Midwest", "Midwest", "South", "West", "Northeast", "Northeast", "South", "Midwest", "South", "South", "West", "Northeast", "South", "West", "Northeast", "South", "West"),
  sub_region = c("East South Central", "Pacific", "Mountain", "West South Central", "Pacific", "Mountain", "New England", "South Atlantic", "South Atlantic", "South Atlantic", "South Atlantic", "Pacific", "Mountain", "East North Central", "East North Central", "West North Central", "West North Central", "East South Central", "West South Central", "New England", "South Atlantic", "New England", "East North Central", "West North Central", "East South Central", "West North Central", "Mountain", "West North Central", "Mountain", "New England", "Middle Atlantic", "Mountain", "Middle Atlantic", "South Atlantic", "West North Central", "East North Central", "West South Central", "Pacific", "Middle Atlantic", "New England", "South Atlantic", "West North Central", "East South Central", "West South Central", "Mountain", "New England", "South Atlantic", "Pacific", "New England", "South Atlantic", "Pacific"),
  stringsAsFactors = FALSE
)

# Step 1: Fetch State Population Estimates (1994-2024) via FRED API
pop_data <- map_df(seq_along(state_codes), ~{
  series_id <- paste0(state_codes[.x], "POP")
  fredr_series_observations(series_id) %>%
    mutate(
      fips = fips_codes[.x],
      state_abbr = state_codes[.x],
      year = as.integer(format(date, "%Y")),
      population = as.numeric(value) * 1000
    ) %>%
    dplyr::select(fips, state_abbr, year, population) %>%
    filter(year >= 1994 & year <= 2024)
}) %>%
  filter(!is.na(population) & population > 0)

# Aggregate population by state (mean over 1994-2024)
pop_data_agg <- pop_data %>%
  group_by(state_abbr) %>%
  summarize(
    avg_population = mean(population, na.rm = TRUE),
    .groups = "drop"
  )

print("Aggregated population data summary:")
print(head(pop_data_agg))

# Step 2: Parse Dates and Trim Spaces
subspecialties_unique_repo <- subspecialties_unique  # Preserve original data
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date`
  )

print("After parsing and filtering, dimensions and date ranges:")
print(dim(subspecialties_unique))
print(range(subspecialties_unique$`Budget Start Date`, na.rm = TRUE))
print(range(subspecialties_unique$`Budget End Date`, na.rm = TRUE))

# Step 3: Expand to Months and Cap at 2024
expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),
    end_month = pmin(floor_date(`Budget End Date`, "month"), as.Date("2024-12-31")),
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month"))
  ) %>%
  unnest(fiscal_months)

print("Expanded fiscal months, unique years:")
print(unique(year(expand_fiscal_months$fiscal_months)))

# Step 4: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months)
  ) %>%
  ungroup()

# Step 5: Aggregate to Total Costs by State
total_costs <- monthly_costs %>%
  group_by(`Organization State`) %>%
  summarize(
    total_funding = sum(monthly_cost, na.rm = TRUE),
    .groups = "drop"
  )

# Step 6: Normalize by Aggregated Population (State-Level, for Map)
# Start with all states from regions and left-join funding and population data
all_states <- regions  # Base dataset with all 51 states/DC
heatmap_data <- all_states %>%
  left_join(pop_data_agg, by = "state_abbr") %>%
  left_join(total_costs, by = c("state_abbr" = "Organization State")) %>%
  mutate(
    total_funding = replace_na(total_funding, 0),  # Fill NA funding with 0
    funding_per_100k = case_when(
      is.na(avg_population) | avg_population <= 0 ~ 0,  # Handle NA or zero population
      TRUE ~ (total_funding / avg_population) * 100000 / 1000  # State-level for map
    )
  )

# Verify state count
print("Number of states in heatmap_data:")
print(nrow(heatmap_data))

# Step 7: Add Region and Sub-Region Information (already included in all_states)

# Step 8: Calculate Summaries and Statistical Comparisons
# Region Summary with Region-Level Normalization
region_summary <- heatmap_data %>%
  group_by(region) %>%
  summarize(
    Number_of_States = n(),
    Total_Funding = sum(total_funding, na.rm = TRUE),
    Total_Population = sum(avg_population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Funding_per_100k = (Total_Funding / Total_Population) * 100000 / 1000,  # Region-level normalization
    Total_Funding_Millions = Total_Funding / 1e6,
    Total_Population_Millions = Total_Population / 1e6,
    Funding_per_100k = round(Funding_per_100k, 2)
  )

# Sub-Region Summary with Sub-Region-Level Normalization
subregion_summary <- heatmap_data %>%
  group_by(sub_region) %>%
  summarize(
    Number_of_States = n(),
    Total_Funding = sum(total_funding, na.rm = TRUE),
    Total_Population = sum(avg_population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Funding_per_100k = (Total_Funding / Total_Population) * 100000 / 1000,  # Sub-region-level normalization
    Total_Funding_Millions = Total_Funding / 1e6,
    Total_Population_Millions = Total_Population / 1e6,
    Funding_per_100k = round(Funding_per_100k, 2)
  )

print("Region summary:")
print(region_summary)
print("Sub-region summary:")
print(subregion_summary)

# Step 9: Non-Parametric Statistical Comparisons with Publication-Ready Tables
# Clean data for statistical tests
heatmap_data_clean <- heatmap_data %>%
  filter(!is.na(funding_per_100k)) %>%
  mutate(
    region = as.factor(region),
    sub_region = as.factor(sub_region)
  )

# Region-Level Kruskal-Wallis Test
kruskal_result_region <- kruskal.test(funding_per_100k ~ region, data = heatmap_data_clean)
kruskal_p_region <- round(kruskal_result_region$p.value, 4)

# Sub-Region-Level Kruskal-Wallis Test
kruskal_result_subregion <- kruskal.test(funding_per_100k ~ sub_region, data = heatmap_data_clean)
kruskal_p_subregion <- round(kruskal_result_subregion$p.value, 4)

# Region Pairwise Dunn's Test
dunn_result_region <- dunnTest(funding_per_100k ~ region, data = heatmap_data_clean, method = "bonferroni")
pairwise_pvalues_region <- dunn_result_region$res %>%
  as.data.frame() %>%
  mutate(
    `Region 1` = sub(" - .*", "", Comparison),
    `Region 2` = sub(".* - ", "", Comparison),
    `P-Value (Unadjusted)` = round(P.unadj, 4),
    `P-Value (Adjusted)` = round(P.adj, 4)
  ) %>%
  dplyr::select(`Region 1`, `Region 2`, `P-Value (Unadjusted)`, `P-Value (Adjusted)`)

# Sub-Region Pairwise Dunn's Test
dunn_result_subregion <- dunnTest(funding_per_100k ~ sub_region, data = heatmap_data_clean, method = "bonferroni")
pairwise_pvalues_subregion <- dunn_result_subregion$res %>%
  as.data.frame() %>%
  mutate(
    `Sub-Region 1` = sub(" - .*", "", Comparison),
    `Sub-Region 2` = sub(".* - ", "", Comparison),
    `P-Value (Unadjusted)` = round(P.unadj, 4),
    `P-Value (Adjusted)` = round(P.adj, 4)
  ) %>%
  dplyr::select(`Sub-Region 1`, `Sub-Region 2`, `P-Value (Unadjusted)`, `P-Value (Adjusted)`)

# Create Publication-Ready Tables
# Table 1: Region Summary
table_data_region <- region_summary %>%
  select(
    Region = region,
    `Number of States` = Number_of_States,
    `Total Funding (Millions USD)` = Total_Funding_Millions,
    `Total Population (Millions)` = Total_Population_Millions,
    `Funding per 100k (Thousands USD)` = Funding_per_100k
  ) %>%
  mutate(
    `Total Funding (Millions USD)` = round(`Total Funding (Millions USD)`, 2),
    `Total Population (Millions)` = round(`Total Population (Millions)`, 2)
  )

region_table <- flextable(table_data_region) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 1: Regional Summary of AI Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = paste("Note: Total funding is in millions of USD, total population is the sum across states in millions, ",
                   "and funding per 100k is in thousands of USD per 100,000 people for the region. ",
                   "Kruskal-Wallis test p-value = ", kruskal_p_region, ".")
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 2: Region Pairwise Comparisons
pvalue_table_region <- flextable(pairwise_pvalues_region) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 2: Pairwise Comparisons of AI Funding per 100k Across Regions (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Pairwise p-values from Dunn's test with Bonferroni correction."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 3: Sub-Region Summary
table_data_subregion <- subregion_summary %>%
  dplyr::select(
    `Sub-Region` = sub_region,
    `Number of States` = Number_of_States,
    `Total Funding (Millions USD)` = Total_Funding_Millions,
    `Total Population (Millions)` = Total_Population_Millions,
    `Funding per 100k (Thousands USD)` = Funding_per_100k
  ) %>%
  mutate(
    `Total Funding (Millions USD)` = round(`Total Funding (Millions USD)`, 2),
    `Total Population (Millions)` = round(`Total Population (Millions)`, 2)
  )

subregion_table <- flextable(table_data_subregion) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 3: Sub-Regional Summary of AI Funding in Surgical Subspecialties (1994-2024)"
  ) %>%
  add_footer_lines(
    values = paste("Note: Total funding is in millions of USD, total population is the sum across states in millions, ",
                   "and funding per 100k is in thousands of USD per 100,000 people for the sub-region. ",
                   "Kruskal-Wallis test p-value = ", kruskal_p_subregion, ".")
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Table 4: Sub-Region Pairwise Comparisons
pvalue_table_subregion <- flextable(pairwise_pvalues_subregion) %>%
  theme_booktabs() %>%
  set_table_properties(width = 1, layout = "autofit") %>%
  align(align = "center", part = "all") %>%
  set_caption(
    caption = "Table 4: Pairwise Comparisons of AI Funding per 100k Across Sub-Regions (1994-2024)"
  ) %>%
  add_footer_lines(
    values = "Note: Pairwise p-values from Dunn's test with Bonferroni correction."
  ) %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Print tables
print(region_table)
print(pvalue_table_region)
print(subregion_table)
print(pvalue_table_subregion)

# Step 10: Create the Single Choropleth Map
state_map <- data.frame(
  state_abbr = state_codes,
  region = tolower(state.name[match(state_codes, state.abb)]),
  stringsAsFactors = FALSE
)

us_map <- map_data("state") %>%
  left_join(state_map, by = "region")

map_data_full <- us_map %>%
  left_join(heatmap_data, by = c("state_abbr" = "state_abbr"))

ggplot(data = map_data_full, aes(x = long, y = lat, group = group, fill = funding_per_100k)) +
  geom_polygon(color = "white", size = 0.1) +
  scale_fill_viridis_c(
    option = "plasma",
    labels = scales::number_format(scale = 1),
    name = "Cumulative Funding\n(Thousands of Dollars per 100k People)",
    na.value = "gray95"
  ) +
  labs(
    title = "AI Funding in Surgical Subspecialties by State and Population",
    caption = "Cumulative funding normalized by average state population (1994-2024) from FRED"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.caption = element_text(size = 10, hjust = 0.5, face = "italic"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  ) +
  coord_map()

# Restore original data
subspecialties_unique <- subspecialties_unique_repo
# ####
# ####
# Figure 4: Surgical Grants evolution over time ####
#     Monthly Grant Funding by Department - Data Processing ####
library(dplyr)
library(lubridate)
library(tidyr)
library(purrr)
subspecialties_unique_repo <- subspecialties_unique

# Step 1: Parse Dates and Trim Spaces
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    # Trim extra spaces
    `Budget Start Date` = str_trim(`Budget Start Date`),
    `Budget End Date` = str_trim(`Budget End Date`),
    
    # Parse dates, handling both date-time and date-only formats
    `Budget Start Date` = case_when(
      str_detect(`Budget Start Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget Start Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget Start Date`, quiet = TRUE)
    ),
    `Budget End Date` = case_when(
      str_detect(`Budget End Date`, "\\d{1,2}/\\d{1,2}/\\d{4} \\d{1,2}:\\d{2}:\\d{2}") ~ 
        mdy_hms(`Budget End Date`, quiet = TRUE),
      TRUE ~ mdy(`Budget End Date`, quiet = TRUE)
    ),
    
    # Convert to Date format
    `Budget Start Date` = as.Date(`Budget Start Date`),
    `Budget End Date` = as.Date(`Budget End Date`)
  ) %>%
  filter(
    !is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
      `Budget Start Date` <= `Budget End Date` # Remove invalid date ranges
  )

# Step 2: Expand to Months
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    start_month = floor_date(`Budget Start Date`, "month"),  # Align start date to first day of the month
    end_month = floor_date(`Budget End Date`, "month")      # Align end date to first day of the month
  )

expand_fiscal_months <- subspecialties_unique %>%
  mutate(
    fiscal_months = map2(start_month, end_month, ~seq.Date(from = .x, to = .y, by = "month")) # Generate monthly sequences
  ) %>%
  unnest(fiscal_months)  # Expand the list column into individual rows

# Step 3: Calculate Monthly Cost
monthly_costs <- expand_fiscal_months %>%
  group_by(`Application ID`) %>%
  mutate(
    monthly_cost = `Total Cost Adjusted` / n_distinct(fiscal_months) # Divide total cost equally across months
  ) %>%
  ungroup()

# Step 4: Summarize Monthly Costs by Department and Fiscal Year
subspecialties_month_summary <- monthly_costs %>%
  mutate(
    fiscal_year = year(fiscal_months),           # Extract year
    fiscal_month = month(fiscal_months, label = TRUE, abbr = TRUE) # Extract abbreviated month
  ) %>%
  group_by(Department, fiscal_year, fiscal_month) %>%
  summarize(
    total_cost = sum(monthly_cost, na.rm = TRUE), # Aggregate monthly costs
    .groups = "drop"                             # Ungroup after summarizing
  )
monthly_costs <- monthly_costs %>%
  mutate(Activity_type = sub("([A-Za-z]+).*", "\\1", Activity))

subspecialties_month_summary_type <- monthly_costs %>%
  mutate(
    fiscal_year = year(fiscal_months),           # Extract year
    fiscal_month = month(fiscal_months, label = TRUE, abbr = TRUE) # Extract abbreviated month
  ) %>%
  group_by(Activity_type, fiscal_year, fiscal_month) %>%
  summarize(
    total_cost = sum(monthly_cost, na.rm = TRUE), # Aggregate monthly costs
    .groups = "drop"                             # Ungroup after summarizing
  )


# Step 5: Concatenate Fiscal Year and Month
subspecialties_month_summary <- subspecialties_month_summary %>%
  mutate(
    fiscal_period = paste(fiscal_year, fiscal_month, sep = "-") # Combine year and month
  )

subspecialties_month_summary_type <- subspecialties_month_summary_type %>%
  mutate(
    fiscal_period = paste(fiscal_year, fiscal_month, sep = "-") # Combine year and month
  )

# Prepare the data for plotting
subspecialties_month_summary <- subspecialties_month_summary %>%
  filter(fiscal_year < 2025) %>%  # Exclude 2025 and beyond
  arrange(fiscal_year, fiscal_month) %>%
  mutate(
    fiscal_date = as.Date(paste(fiscal_year, fiscal_month, "01", sep = "-"), "%Y-%b-%d") # Convert to Date format
  )

subspecialties_month_summary_type <- subspecialties_month_summary_type %>%
  filter(fiscal_year < 2025) %>%  # Exclude 2025 and beyond
  arrange(fiscal_year, fiscal_month) %>%
  mutate(
    fiscal_date = as.Date(paste(fiscal_year, fiscal_month, "01", sep = "-"), "%Y-%b-%d") # Convert to Date format
  )

subspecialties_unique <- subspecialties_unique_repo


#     Monthly Grant Funding by Department - Data Visualization ####
library(ggplot2)
library(scales)
library(dplyr)

# Create the line graph expanded
ggplot(subspecialties_month_summary, aes(x = fiscal_date, y = total_cost, color = Department, group = Department)) +
  geom_line(size = 1.2) +  # Thicker lines for better visibility
  scale_color_brewer(palette = "Dark2") +  # Use a colorblind-friendly palette
  labs(
    title = NULL,
    x = NULL,
    y = "Monthly Grant Funding (in USD)",
    color = NULL
  ) +
  theme_minimal(base_size = 14) +  # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_date(
    limits = as.Date(c("1993-01-01", "2024-12-31")),  # Set x-axis range from 1990 to 2024
    date_breaks = "3 years",  # Show labels at 5-year intervals
    date_labels = "%Y"        # Display only the year in the labels
  ) +
  scale_y_continuous(labels = scales::dollar)  # Format y-axis labels as dollars

# Monthly Line Graph in Millions
ggplot(subspecialties_month_summary, aes(x = fiscal_date, y = total_cost / 1e6, color = Department, group = Department)) +
  geom_line(size = 1.2) +  # Thicker lines for better visibility
  scale_color_brewer(palette = "Dark2") +  # Use a colorblind-friendly palette
  labs(
    title = NULL,
    x = NULL,
    y = "Monthly Grant Funding (in Millions USD)",  # Update y-axis label
    color = NULL
  ) +
  theme_minimal(base_size = 14) +  # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_date(
    limits = as.Date(c("1993-01-01", "2024-12-31")),  # Set x-axis range from 1990 to 2024
    date_breaks = "3 years",  # Show labels every 3 years
    date_labels = "%Y"        # Display only the year in the labels
  ) +
  scale_y_continuous(
    labels = scales::number_format(scale = 1, suffix = "M")  # Format y-axis labels in millions
  )


# Grant funding evolution over time by grant by award type (R/K/T/F/etc.)

#     Monthly Grant Funding by Activity Type - Data Visualization ####
# Monthly Line Graph in Millions
ggplot(subspecialties_month_summary_type, aes(x = fiscal_date, y = total_cost / 1e6, color = Activity_type, group = Activity_type)) +
  geom_line(size = 1.2) +  # Thicker lines for better visibility
  #scale_color_brewer(palette = "") +  # Use a colorblind-friendly palette
  labs(
    title = NULL,
    x = NULL,
    y = "Monthly Grant Funding (in Millions USD)",  # Update y-axis label
    color = NULL
  ) +
  theme_minimal(base_size = 14) +  # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_date(
    limits = as.Date(c("1993-01-01", "2024-12-31")),  # Set x-axis range from 1990 to 2024
    date_breaks = "3 years",  # Show labels every 3 years
    date_labels = "%Y"        # Display only the year in the labels
  ) +
  scale_y_continuous(
    labels = scales::number_format(scale = 1, suffix = "M")  # Format y-axis labels in millions
  )




#     Yearly Grant Funding by Department - Data Processing ####
#DEPARTMENT

subspecialties_unique_repo <- subspecialties_unique

# Convert Budget Start Date and Budget End Date to Date format, and handle missing/invalid dates
subspecialties_unique <- subspecialties_unique %>%
  mutate(
    `Budget Start Date` = mdy_hms(`Budget Start Date`, quiet = TRUE),
    `Budget End Date` = mdy_hms(`Budget End Date`, quiet = TRUE)
  ) %>%
  filter(!is.na(`Budget Start Date`) & !is.na(`Budget End Date`) & 
           is.finite(`Budget Start Date`) & is.finite(`Budget End Date`))

# Create a sequence of fiscal years that each grant spans
expand_fiscal_years <- subspecialties_unique %>%
  rowwise() %>%
  mutate(
    fiscal_years = list(seq(year(`Budget Start Date`), year(`Budget End Date`), by = 1))
  ) %>%
  unnest(fiscal_years)   

# Calculate the annual cost by distributing the total cost equally across the fiscal years
annual_costs <- expand_fiscal_years %>%
  group_by(`Application ID`) %>%
  mutate(
    annual_cost = `Total Cost Adjusted` / n()
  ) %>%
  ungroup()

# Summarize the total grant funding for each department/grant type by fiscal year
subspecialties_year_summary <- annual_costs %>%
  group_by(Department, fiscal_years) %>%
  summarize(total_cost = sum(annual_cost, na.rm = TRUE)) %>%
  ungroup()

subspecialties_year_summary_type <- annual_costs %>%
  group_by(Activity_type, fiscal_years) %>%
  summarize(total_cost = sum(annual_cost, na.rm = TRUE)) %>%
  ungroup()

# Filter out the year 2024
subspecialties_year_summary <- subspecialties_year_summary %>%
  filter(fiscal_years < 2025)

subspecialties_year_summary_type <- subspecialties_year_summary_type %>%
  filter(fiscal_years < 2025)

subspecialties_unique <- subspecialties_unique_repo


#     Yearly Grant Funding by Department - Data Visualization ####
# Create the graph
ggplot(subspecialties_year_summary, aes(x = fiscal_years, y = total_cost, color = Department)) +
  geom_line(size = 1.2) + # Thicker lines for better visibility
  geom_point(size = 2) +  # Points to highlight data
  scale_color_brewer(palette = "Dark2") + # Use a colorblind-friendly palette without yellow
  labs(
    title = "Total Grant Funding for Each Department by Fiscal Year (Subspecialties)",
    x = "Fiscal Year",
    y = "Total Grant Funding (in USD)",
    color = "Department"
  ) +
  theme_minimal(base_size = 14) + # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = scales::dollar) # Format y-axis labels as dollars

# Yearly Time Graph in Millions
ggplot(subspecialties_year_summary, aes(x = fiscal_years, y = total_cost / 1e6, color = Department)) +
  geom_line(size = 1.2) + # Thicker lines for better visibility
  scale_color_brewer(palette = "Dark2") + # Use a colorblind-friendly palette without yellow
  labs(
    title = NULL,
    x = NULL,
    y = "Total Grant Funding (in Millions USD)",
    color = NULL
  ) +
  theme_minimal(base_size = 14) + # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_continuous(
    breaks = seq(1994, max(subspecialties_year_summary$fiscal_years), by = 3), # Start at 1994 and continue every 3 years
    labels = seq(1994, max(subspecialties_year_summary$fiscal_years), by = 3)  # Label every 3 years
  ) +
  scale_y_continuous(
    labels = scales::number_format(scale = 1, suffix = "M") # Format y-axis labels in millions
  )



subspecialties_unique <- subspecialties_unique_repo
#     Yearly Grant Funding by Grant Type - Data Visualization ####
ggplot(subspecialties_year_summary_type, aes(x = fiscal_years, y = total_cost / 1e6, color = Activity_type)) +
  geom_line(size = 1.2) + # Thicker lines for better visibility
  #scale_color_brewer(palette = "Dark2") + # Use a colorblind-friendly palette without yellow
  labs(
    title = NULL,
    x = NULL,
    y = "Total Grant Funding (in Millions USD)",
    color = NULL
  ) +
  theme_minimal(base_size = 14) + # Larger base font size for clarity
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.major = element_line(color = "gray80"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_continuous(
    breaks = seq(1994, max(subspecialties_year_summary$fiscal_years), by = 3), # Start at 1994 and continue every 3 years
    labels = seq(1994, max(subspecialties_year_summary$fiscal_years), by = 3)  # Label every 3 years
  ) +
  scale_y_continuous(
    labels = scales::number_format(scale = 1, suffix = "M") # Format y-axis labels in millions
  )

# ####
# ####
# Figure 5: Distribution of Grants by Recipient Characteristics [Use All Subspecialties Data] ####
#     Grant Recipient Characteristics - Data Processing ####
# Create new variables based on conditions
subspecialties_new <- subspecialties_new %>%
  mutate(
    Category = case_when(
      MD == "Yes" & PhD != "Yes" ~ "MD_only",      # MD is Yes but PhD is not Yes
      MD == "Yes" & PhD == "Yes" ~ "MDPhD",        # Both MD and PhD are Yes
      MD != "Yes" & PhD == "Yes" ~ "PhD_only",     # PhD is Yes but MD is not Yes
      TRUE ~ "Others"                              # Any other combination
    )
  )

subspecialties_new_2021 <- subspecialties_new_2021 %>%
  mutate(
    Category = case_when(
      MD == "Yes" & PhD != "Yes" ~ "MD_only",      # MD is Yes but PhD is not Yes
      MD == "Yes" & PhD == "Yes" ~ "MDPhD",        # Both MD and PhD are Yes
      MD != "Yes" & PhD == "Yes" ~ "PhD_only",     # PhD is Yes but MD is not Yes
      TRUE ~ "Others"                              # Any other combination
    )
  )

# Verify the new variable
table(subspecialties_new$Category)
table(subspecialties_new_2021$Category)

#     Breakdown of Total Funding Sorted by Degree and Department ####  
library(dplyr)
library(ggplot2)
library(viridis)

# Step 1: Summarize the total funding adjusted by Category and Department
funding_summary <- subspecialties_new %>%
  group_by(Category, Department) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),  # Total funding per group
    .groups = "drop"
  ) %>%
  mutate(
    # Reorder and relabel Category
    Category = factor(Category, levels = c("MD_only", "PhD_only", "MDPhD", "Others"), 
                      labels = c("MD", "PhD", "MD/PhD", "Other"))
  )

# Step 2: Create a side-by-side bar plot with the viridis color theme
ggplot(funding_summary, aes(x = Department, y = total_funding / 1e6, fill = Category)) +
  geom_bar(stat = "identity", position = "dodge") +  # Side-by-side bars for each category
  scale_fill_viridis_d(name = "Degree Category", option = "plasma") +  # Use viridis palette
  labs(
    title = NULL,
    x = NULL,
    y = "Total Funding (in Millions USD)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for readability
    legend.position = "bottom"
  )

#     Breakdown of Average Total Grants Issued by Degree ####
# Step 1: Summarize data with average funding and 95% CI
average_funding_summary <- subspecialties_new %>%
  group_by(Category) %>%
  summarize(
    avg_funding = mean(`Total Cost Adjusted`, na.rm = TRUE),  # Calculate mean
    se = sd(`Total Cost Adjusted`, na.rm = TRUE) / sqrt(n()),  # Calculate standard error
    lower_ci = avg_funding - qt(0.975, df = n() - 1) * se,     # Lower bound of 95% CI
    upper_ci = avg_funding + qt(0.975, df = n() - 1) * se,     # Upper bound of 95% CI
    .groups = "drop"
  ) %>%
  mutate(
    # Relabel Category for cleaner display
    Category = factor(Category, levels = c("MD_only", "PhD_only", "MDPhD", "Others"), 
                      labels = c("MD", "PhD", "MD/PhD", "Other"))
  )

# Step 2: Create the bar plot with 95% CI
ggplot(average_funding_summary, aes(x = Category, y = avg_funding / 1e6, fill = Category)) +
  geom_bar(stat = "identity", width = 0.7) +  # Bar plot for average funding
  geom_errorbar(
    aes(ymin = lower_ci / 1e6, ymax = upper_ci / 1e6),  # Add error bars for 95% CI
    width = 0.2,
    color = "black"
  ) +
  scale_fill_viridis_d(option = "plasma", name = "Degree Category") +  # Use viridis palette
  labs(
    title = NULL,
    x = NULL,
    y = "Average Funding (in Millions USD)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",  # Remove legend as categories are labeled on x-axis
    axis.text.x = element_text(size = 12),  # Adjust x-axis text size
    axis.text.y = element_text(size = 12)   # Adjust y-axis text size
  )






#     Breakdown of Average Total Grants Issued by Degree by Department ####
# Step 1: Summarize data with average funding and 95% CI by Department and Category
average_funding_by_dept <- subspecialties_new %>%
  group_by(Department, Category) %>%
  summarize(
    avg_funding = mean(`Total Cost Adjusted`, na.rm = TRUE),  # Calculate mean
    se = sd(`Total Cost Adjusted`, na.rm = TRUE) / sqrt(n()),  # Calculate standard error
    lower_ci = pmax(0, avg_funding - qt(0.975, df = n() - 1) * se),  # Lower bound of 95% CI, limited to 0
    upper_ci = avg_funding + qt(0.975, df = n() - 1) * se,     # Upper bound of 95% CI
    .groups = "drop"
  ) %>%
  mutate(
    # Relabel Category for cleaner display
    Category = factor(Category, levels = c("MD_only", "PhD_only", "MDPhD", "Others"), 
                      labels = c("MD", "PhD", "MD/PhD", "Other"))
  )

# Step 2: Create the bar plot with 95% CI
library(ggplot2)
library(scales)  # For label customization

ggplot(average_funding_by_dept, aes(x = Department, y = avg_funding / 1e6, fill = Category)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +  # Side-by-side bars for each category
  geom_errorbar(
    aes(ymin = lower_ci / 1e6, ymax = upper_ci / 1e6),  # Add error bars for 95% CI
    position = position_dodge(width = 0.7),  # Align error bars with bars
    width = 0.2,
    color = "black"
  ) +
  scale_fill_viridis_d(option = "plasma", name = "Degree Category") +  # Use viridis palette
  scale_y_continuous(
    name = "Average Funding (in Millions USD)",
    labels = function(x) paste0(x, "M")  # Append "M" to y-axis labels
  ) +
  labs(
    title = NULL,
    x = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),  # Rotate x-axis labels for readability
    axis.text.y = element_text(size = 12),  # Adjust y-axis text size
    legend.position = "bottom"
  )


#     Gender breakdown of total funding by department ####
view(subspecialties_new)

# Summarize the data by Department and Gender
gender_funding_summary <- subspecialties_new %>%
  group_by(Department, Gender) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),
    .groups = "drop"
  )

# Create the graph with labels
ggplot(gender_funding_summary, aes(x = Department, y = total_funding / 1e6, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +  # Side-by-side bars for each gender
  geom_text(
    aes(label = paste0(round(total_funding / 1e6, 1), "M")),  # Labels in millions with "M"
    position = position_dodge(width = 0.9),  # Adjust text placement to match bars
    vjust = -0.3,  # Move text slightly above bars
    size = 5  # Adjust text size
  ) +
  scale_fill_manual(values = c("Male" = "skyblue", "Female" = "pink")) +  # Custom colors for gender
  scale_y_continuous(
    name = "Total Funding (in Millions USD)",
    labels = function(x) paste0(x, "M")  # Append "M" to y-axis labels
  ) +
  labs(
    title = NULL,
    x = NULL,
    fill = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for clarity
    legend.position = "bottom"
  )

#     Gender breakdown by number of total grants by department ####
# Summarize the data by Department and Gender
gender_grants_summary <- subspecialties_new %>%
  group_by(Department, Gender) %>%
  summarize(
    total_grants = n(),  # Count the number of grants
    .groups = "drop"
  )

# Create the graph with labels
ggplot(gender_grants_summary, aes(x = Department, y = total_grants, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +  # Side-by-side bars for each gender
  geom_text(
    aes(label = total_grants),  # Add grant counts as labels
    position = position_dodge(width = 0.9),  # Adjust text placement to match bars
    vjust = -0.3,  # Move text slightly above bars
    size = 5  # Adjust text size for readability
  ) +
  scale_fill_manual(values = c("Male" = "skyblue", "Female" = "pink")) +  # Custom colors for gender
  labs(
    title = NULL,
    x = NULL,
    y = "Number of Grants",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for clarity
    legend.position = "bottom"
  )


#     Average funding by gender by department ####

# Step 1: Summarize Data
gender_avg_funding_summary <- subspecialties_new %>%
  group_by(Department, Gender) %>%
  summarize(
    mean_funding = mean(`Total Cost Adjusted`, na.rm = TRUE),  # Calculate mean funding
    se = sd(`Total Cost Adjusted`, na.rm = TRUE) / sqrt(n()),  # Standard error
    lower_ci = pmax(0, mean_funding - qt(0.975, df = n() - 1) * se),    # Lower bound of 95% CI, set to 0 if negative
    upper_ci = mean_funding + qt(0.975, df = n() - 1) * se,    # Upper bound of 95% CI
    .groups = "drop"
  )

# Step 2: Perform Pairwise T-Tests for Each Department
p_values <- subspecialties_2021 %>%
  group_by(Department) %>%
  summarize(
    p_value = t.test(`Total Cost Adjusted` ~ Gender, data = cur_data())$p.value,
    .groups = "drop"
  )

# Merge p-values with summary data
gender_avg_funding_summary <- gender_avg_funding_summary %>%
  left_join(p_values, by = "Department")

# Step 3: Create the Plot
ggplot(gender_avg_funding_summary, aes(x = Department, y = mean_funding / 1e6, fill = Gender)) +
  geom_bar(stat = "identity", position = "dodge") +  # Side-by-side bars
  geom_errorbar(
    aes(ymin = lower_ci / 1e6, ymax = upper_ci / 1e6),  # Error bars for 95% CI
    position = position_dodge(width = 0.9),  # Align error bars with bars
    width = 0.25  # Width of error bars
  ) +
  geom_text(
    aes(
      x = Department,
      y = max(mean_funding / 1e6, na.rm = TRUE) + 0.5,  # Position above bars
      label = ifelse(p_value < 0.05, "*", "")           # Add "*" if p-value < 0.05
    ),
    inherit.aes = FALSE,
    size = 5
  ) +
  scale_fill_manual(values = c("Male" = "skyblue", "Female" = "pink")) +  # Custom colors
  scale_y_continuous(
    name = "Average Funding (in Millions USD)",
    labels = function(x) paste0(x, "M"),  # Append "M" to y-axis labels
    expand = expansion(mult = c(0, 0.05))  # Ensure the lower bound is 0
  ) +
  labs(
    title = NULL,
    x = NULL,
    fill = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for clarity
    legend.position = "bottom"
  )



# ####
# ####
# Figure 6: Discordance between AI funding and domestic health burden as DALYs [Use 2021+ Data] ####
#     Total AI Funding by Disease Category ####
# Step 1: Summarize total funding by Disease Category (case-insensitive)
manual_categorization_total <- subspecialties_new_2021 %>%
  mutate(`Manual Categorization` = str_to_lower(str_trim(`Manual Categorization`))) %>%  # Convert to lowercase & trim spaces
  group_by(`Manual Categorization`) %>%
  summarise(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),  # Total funding per category
    .groups = "drop"
  )

# Step 2: Create a Bar Plot for Total Funding with Labels
ggplot(manual_categorization_total, aes(x = reorder(`Manual Categorization`, -total_funding), y = total_funding / 1e6, fill = `Manual Categorization`)) +
  geom_bar(stat = "identity") +
  geom_text(
    aes(label = round(total_funding / 1e6, 1)),  # Add labels in millions
    vjust = -0.5,  # Position above the bars
    size = 4       # Text size
  ) +
  labs(
    title = "Total Funding by Disease Category Since 2021",
    x = NULL,
    y = "Total Funding (in Millions USD)",
    fill = "Category"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for readability
    legend.position = "none"  # Remove legend if not needed
  )


#     Average AI Funding by Disease Category ####
# Step 1: Summarize funding data by Disease Category (case-insensitive)
manual_categorization_summary <- subspecialties_new_2021 %>%
  mutate(`Manual Categorization` = str_to_lower(str_trim(`Manual Categorization`))) %>%  # Convert to lowercase & trim spaces
  group_by(`Manual Categorization`) %>%
  summarize(
    mean_funding = mean(`Total Cost Adjusted`, na.rm = TRUE),  # Calculate mean funding
    se = sd(`Total Cost Adjusted`, na.rm = TRUE) / sqrt(n()),  # Standard error
    lower_ci = mean_funding - qt(0.975, df = n() - 1) * se,    # Lower bound of 95% CI
    upper_ci = mean_funding + qt(0.975, df = n() - 1) * se,    # Upper bound of 95% CI
    .groups = "drop"
  )

# Step 2: Create a Bar Plot with Error Bars
ggplot(manual_categorization_summary, aes(x = reorder(`Manual Categorization`, -mean_funding), y = mean_funding / 1e6, fill = `Manual Categorization`)) +
  geom_bar(stat = "identity") +
  geom_errorbar(
    aes(ymin = lower_ci / 1e6, ymax = upper_ci / 1e6),  # Error bars for 95% CI
    width = 0.25
  ) +
  labs(
    title = "Average Funding per Disease Category Since 2021",
    x = "Manual Categorization",
    y = "Average Funding (in Millions USD)",
    fill = "Category"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for readability
    legend.position = "none"  # Remove legend if not needed
  )

#     AI Funding vs. Domestic Health Burden ####
# Step 1: Filter daly_yld_yll
filtered_daly <- daly_yld_yll %>%
  filter(
    sex_name == "Both",
    metric_name == "Number",
    measure_id == 2
  ) %>%
  dplyr::select(
    cause_name,
    daly_value = val,  # Rename val to daly_value
    lower,
    upper
  )

# Step 2: Aggregate Total Cost Adjusted by Manual Categorization
manual_categorization_total <- subspecialties_new_2021 %>%
  group_by(`Manual Categorization`) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),  # Total funding per category
    .groups = "drop"
  )

# Step 3: Merge datasets on cause_name and Manual Categorization
comparison_data <- manual_categorization_total %>%
  mutate(`Manual Categorization` = tolower(`Manual Categorization`)) %>%
  inner_join(
    filtered_daly %>% mutate(cause_name = tolower(cause_name)), 
    by = c("Manual Categorization" = "cause_name")
  )


# Step 4: Visualize the Comparison with Secondary Y-Axis, Trendline, and Equation
ggplot(comparison_data, aes(x = reorder(`Manual Categorization`, -total_funding))) +
  geom_bar(aes(y = total_funding / 1e6), stat = "identity", fill = "skyblue") +
  geom_point(aes(y = (daly_value / 1e6) * 10), color = "red", size = 3) +  # Scale DALY values by a factor
  geom_errorbar(
    aes(
      ymin = (lower / 1e6) * 10,
      ymax = (upper / 1e6) * 10,
      y = (daly_value / 1e6) * 10
    ),
    width = 0.2,
    color = "red"
  ) +  # Add scaled error bars for DALY bounds
  geom_smooth(
    aes(y = (daly_value / 1e6) * 10, group = 1),
    method = "lm",
    se = FALSE,
    color = "darkred",
    linetype = "dashed"
  ) +  # Add trendline for DALYs
  scale_y_continuous(
    name = "Total Funding (in Millions)",
    labels = function(x) paste0(x, "M"),  # Append "M" to y-axis labels
    sec.axis = sec_axis(
      trans = ~ . / 10,  # Scale back DALYs to original values for labeling
      name = "DALYs (in Millions)",
      labels = function(x) paste0(x, "M")
    )
  ) +
  labs(
    title = NULL,
    x = NULL,
    caption = "Blue bars represent total funding; Red dots and error bars represent DALYs; Dashed line shows DALY trend"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for clarity
    axis.title.y.right = element_text(color = "red"),   # Make DALY y-axis label red
    axis.text.y.right = element_text(color = "red")     # Make DALY y-axis tick labels red
  ) +
  # Add equation and R^2 for DALY trendline
  stat_regline_equation(
    aes(
      label = paste(..eq.label.., ..rr.label.., sep = "~~~"),
      y = (daly_value / 1e6) * 10,
      x = seq_along(daly_value)
    ),
    inherit.aes = FALSE,
    label.x.npc = 0.65,
    label.y.npc = 0.95,  # Position of the equation on the plot
    color = "darkred"
  ) %>%
  dplyr::select(cause_name, daly_value = val, lower, upper)  # Include lower and upper bounds

# Step 2: Aggregate Total Cost Adjusted by Manual Categorization
manual_categorization_total <- subspecialties_new_2021 %>%
  group_by(`Manual Categorization`) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),  # Total funding per category
    .groups = "drop"
  )

# Step 3: Merge datasets on cause_name and Manual Categorization
comparison_data <- manual_categorization_total %>%
  inner_join(filtered_daly, by = c("Manual Categorization" = "cause_name"))

# Step 4: Visualize the Comparison with Secondary Y-Axis, Trendline, and Equation
ggplot(comparison_data, aes(x = reorder(`Manual Categorization`, -total_funding))) +
  geom_bar(aes(y = total_funding / 1e6), stat = "identity", fill = "skyblue") +
  geom_point(aes(y = (daly_value / 1e6) * 10), color = "red", size = 3) +  # Scale DALY values by a factor
  geom_errorbar(
    aes(
      ymin = (lower / 1e6) * 10,
      ymax = (upper / 1e6) * 10,
      y = (daly_value / 1e6) * 10
    ),
    width = 0.2,
    color = "red"
  ) +  # Add scaled error bars for DALY bounds
  geom_smooth(
    aes(y = (daly_value / 1e6) * 10, group = 1),
    method = "lm",
    se = FALSE,
    color = "darkred",
    linetype = "dashed"
  ) +  # Add trendline for DALYs
  scale_y_continuous(
    name = "Total Funding (in Millions)",
    labels = function(x) paste0(x, "M"),  # Append "M" to y-axis labels
    sec.axis = sec_axis(
      trans = ~ . / 10,  # Scale back DALYs to original values for labeling
      name = "DALYs (in Millions)",
      labels = function(x) paste0(x, "M")
    )
  ) +
  labs(
    title = NULL,
    x = NULL,
    caption = "Blue bars represent total funding; Red dots and error bars represent DALYs; Dashed line shows DALY trend"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # Rotate x-axis labels for clarity
    axis.title.y.right = element_text(color = "red"),   # Make DALY y-axis label red
    axis.text.y.right = element_text(color = "red")     # Make DALY y-axis tick labels red
  ) +
  # Add equation and R^2 for DALY trendline
  stat_regline_equation(
    aes(
      label = paste(..eq.label.., ..rr.label.., sep = "~~~"),
      y = (daly_value / 1e6) * 10,
      x = seq_along(daly_value)
    ),
    inherit.aes = FALSE,
    label.x.npc = 0.65,
    label.y.npc = 0.95,  # Position of the equation on the plot
    color = "darkred"
  )

#     AI Funding per DALY by Disease Category ####
library(dplyr)
library(ggplot2)

# Step 1: Filter daly_yld_yll
filtered_daly <- daly_yld_yll %>%
  filter(
    sex_name == "Both",
    metric_name == "Number",
    measure_id == 2
  ) %>%
  dplyr::select(cause_name, daly_value = val)  # Select relevant columns for comparison

# Step 2: Aggregate Total Cost Adjusted by Manual Categorization
manual_categorization_total <- subspecialties_new_2021 %>%
  group_by(`Manual Categorization`) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),  # Total funding per category
    .groups = "drop"
  )

# Step 3: Merge datasets on cause_name and Manual Categorization
comparison_data <- manual_categorization_total %>%
  inner_join(filtered_daly %>% mutate(cause_name = tolower(cause_name)), by = c("Manual Categorization" = "cause_name"))

# Step 4: Calculate Overall Dollars per DALY
overall_dollars_per_daly <- comparison_data %>%
  summarize(
    total_funding_all = sum(total_funding, na.rm = TRUE),
    total_dalys_all = sum(daly_value, na.rm = TRUE)
  ) %>%
  mutate(avg_dollars_per_daly = total_funding_all / total_dalys_all) %>%
  pull(avg_dollars_per_daly)

# Step 5: Calculate Dollars per DALY and Difference from Average
comparison_data <- comparison_data %>%
  mutate(
    dollars_per_daly = total_funding / daly_value,
    diff_from_avg = dollars_per_daly - overall_dollars_per_daly  # Difference from average
  )

# Step 6: Create Horizontal Plot Showing Difference from Average with Numbers
ggplot(comparison_data, aes(x = reorder(`Manual Categorization`, diff_from_avg), y = diff_from_avg)) +
  geom_bar(stat = "identity", aes(fill = diff_from_avg > 0), width = 0.7) +
  geom_text(
    aes(label = round(diff_from_avg, 2)),  # Add difference as text
    hjust = ifelse(comparison_data$diff_from_avg > 0, -0.2, 1.2),  # Adjust text position based on bar direction
    color = "black",
    size = 3
  ) +
  scale_fill_manual(values = c("TRUE" = "skyblue", "FALSE" = "coral")) +  # Positive and negative differences
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +  # Horizontal line at zero
  labs(
    title = "Difference from Average Dollars per DALY by Level 2 Disease Category",
    subtitle = paste("Average Dollars per DALY =", round(overall_dollars_per_daly, 2)),
    x = "Manual Categorization",
    y = "Difference from Average Dollars per DALY (USD)",
    fill = "Above Average"
  ) +
  coord_flip() +  # Make the plot horizontal
  theme_minimal(base_size = 14) +
  theme(
    axis.text.y = element_text(size = 10),  # Adjust y-axis text size
    legend.position = "bottom"
  )

#     Difference in Funding per DALY by Disease Category ####
# Step 1: Filter and Prepare DALY Data
filtered_daly <- daly_yld_yll %>%
  filter(
    metric_name == "Number",
    measure_id == 2
  ) %>%
  dplyr::select(cause_name, sex_name, daly_value = val)

# Pivot to wide format to get Male, Female, and Both columns
daly_with_proportions <- filtered_daly %>%
  pivot_wider(names_from = sex_name, values_from = daly_value) %>%
  mutate(
    male_proportion = Male / Both,
    female_proportion = Female / Both
  ) %>%
  dplyr::select(cause_name, Both, male_proportion, female_proportion)

# Step 2: Aggregate Funding Data and Merge with DALY Proportions
manual_categorization_total <- subspecialties_new_2021 %>%
  group_by(`Manual Categorization`) %>%
  summarize(
    total_funding = sum(`Total Cost Adjusted`, na.rm = TRUE),
    .groups = "drop"
  )

comparison_data <- manual_categorization_total %>%
  inner_join(filtered_daly %>% mutate(cause_name = tolower(cause_name)), by = c("Manual Categorization" = "cause_name"))

# Step 3: Calculate Overall Dollars per DALY
overall_dollars_per_daly <- comparison_data %>%
  summarize(
    total_funding_all = sum(total_funding, na.rm = TRUE),
    total_dalys_all = sum(Both, na.rm = TRUE)
  ) %>%
  mutate(avg_dollars_per_daly = total_funding_all / total_dalys_all) %>%
  pull(avg_dollars_per_daly)

# Step 4: Calculate Dollars per DALY and Difference from Average
comparison_data <- comparison_data %>%
  mutate(
    dollars_per_daly = total_funding / Both,
    diff_from_avg = dollars_per_daly - overall_dollars_per_daly,
    female_segment = diff_from_avg * female_proportion,  # Female segment of the bar
    male_segment = diff_from_avg * male_proportion,  # Male segment of the bar
    female_percentage = female_proportion * 100  # Female % for annotation
  )

# Step 5: Prepare Data for Stacked Bar Plot
stacked_data <- comparison_data %>%
  pivot_longer(
    cols = c(female_segment, male_segment),
    names_to = "gender",
    values_to = "segment_value"
  ) %>%
  mutate(
    gender = factor(ifelse(gender == "male_segment", "Male", "Female"), levels = c("Female", "Male"))
  )

# Step 6: Create Stacked Bar Plot
ggplot(stacked_data, aes(x = reorder(`Manual Categorization`, diff_from_avg), y = segment_value, fill = gender)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +  # Horizontal line at zero
  # Add total difference per DALY dynamically positioned
  geom_text(
    data = comparison_data,
    aes(
      x = `Manual Categorization`,
      y = ifelse(diff_from_avg > 0, diff_from_avg + 0.5, diff_from_avg - 0.5),  # Adjust text position
      label = round(diff_from_avg, 2)
    ),
    hjust = ifelse(comparison_data$diff_from_avg > 0, -0.2, 1.2),  # Adjust alignment for positive/negative bars
    color = "black",
    inherit.aes = FALSE,
    size = 3
  ) +
  # Add % Female mirrored over zero
  geom_text(
    data = comparison_data,
    aes(
      x = `Manual Categorization`,
      y = ifelse(diff_from_avg > 0, -0.5, 0.5),  # Mirror percentages over zero
      label = paste0(round(female_percentage, 1), "%")
    ),
    hjust = ifelse(comparison_data$diff_from_avg > 0, 1.2, -0.2),  # Adjust alignment for positive/negative bars
    color = "black",
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_fill_manual(values = c("Female" = "pink", "Male" = "skyblue")) +  # Custom colors
  labs(
    title = NULL,
    subtitle = paste("Average Dollars Spent per All Cause DALY =", round(overall_dollars_per_daly, 2)),
    x = NULL,
    y = "Difference from Average Dollars Spent per DALY (USD)",
    fill = NULL
  ) +
  coord_flip() +  # Horizontal bar plot
  theme_minimal(base_size = 14) +
  theme(
    axis.text.y = element_text(size = 10),  # Adjust y-axis text size
    legend.position = "bottom"
  )

# ####
# ####
# Table Data ####
# Adding DALYs to 2021+ Dataset ####
# Step 1: Filter DALYs for "Both" sexes and "Female" separately
daly_total <- daly_yld_yll %>%
  filter(
    str_to_lower(sex_name) == "both",
    str_to_lower(metric_name) == "number",
    str_to_lower(measure_name) == "dalys (disability-adjusted life years)"
  ) %>%
  dplyr::select(Disease_Category = cause_name, Total_DALYs = val)

daly_female <- daly_yld_yll %>%
  filter(
    str_to_lower(sex_name) == "female",
    str_to_lower(metric_name) == "number",
    str_to_lower(measure_name) == "dalys (disability-adjusted life years)"
  ) %>%
  dplyr::select(Disease_Category = cause_name, Female_DALYs = val)

# Step 2: Aggregate DALYs by Disease Category
daly_total_summarized <- daly_total %>%
  group_by(Disease_Category) %>%
  summarise(Total_DALYs = sum(Total_DALYs, na.rm = TRUE), .groups = "drop")

daly_female_summarized <- daly_female %>%
  group_by(Disease_Category) %>%
  summarise(Female_DALYs = sum(Female_DALYs, na.rm = TRUE), .groups = "drop")

# Step 3: Standardize `Manual Categorization` and `Disease_Category` for case-insensitive merging
subspecialties_new_2021 <- subspecialties_new_2021 %>%
  mutate(`Manual Categorization` = str_to_lower(str_trim(`Manual Categorization`)))

daly_total_summarized <- daly_total_summarized %>%
  mutate(Disease_Category = str_to_lower(str_trim(Disease_Category)))

daly_female_summarized <- daly_female_summarized %>%
  mutate(Disease_Category = str_to_lower(str_trim(Disease_Category)))

# Step 4: Merge DALY data with subspecialties_new_2021 (case-insensitive)
subspecialties_new_2021 <- subspecialties_new_2021 %>%
  left_join(daly_total_summarized, by = c("Manual Categorization" = "Disease_Category")) %>%
  left_join(daly_female_summarized, by = c("Manual Categorization" = "Disease_Category"))

# Step 5: Replace missing DALY values with 0 (to avoid NA issues)
subspecialties_new_2021 <- subspecialties_new_2021 %>%
  mutate(
    Total_DALYs = replace_na(Total_DALYs, 0),
    Female_DALYs = replace_na(Female_DALYs, 0)
  )




# THE Comprehensive Table ####
# Function to create summary tables for different categories, sorted by total funding
create_summary <- function(df, group_col) {
  df %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      Total_Grants = n(),  # Count the number of grants in each category
      Unique_Investigators = n_distinct(`Contact PI Person ID`),  # Count unique investigators
      Total_Cost_Adjusted = sum(`Total Cost Adjusted`, na.rm = TRUE),
      Average_DALYs = mean(Total_DALYs, na.rm = TRUE),
      Average_DALYs_Female = mean(Female_DALYs, na.rm = TRUE)
    ) %>%
    mutate(
      Grants_Per_Investigator = Total_Grants / Unique_Investigators,  # NEW METRIC
      Funding_Per_Grant = Total_Cost_Adjusted / Total_Grants,
      Funding_Per_Investigator = Total_Cost_Adjusted / Unique_Investigators,
      Cost_Per_DALY = Total_Cost_Adjusted / Average_DALYs,
      Percent_DALYs_Female = (Average_DALYs_Female / Average_DALYs) * 100,
      Cost_Per_Female_DALY = Cost_Per_DALY * (Percent_DALYs_Female / 100)
    ) %>%
    rename(Category = .data[[group_col]]) %>%
    arrange(desc(Total_Cost_Adjusted))  # Sort by highest funding
}

# Generate individual tables for each category
summary_disease <- create_summary(subspecialties_new_2021, "Manual Categorization")
summary_department <- create_summary(subspecialties_new_2021, "Department")
summary_gender <- create_summary(subspecialties_new_2021, "Gender")
summary_activity <- create_summary(subspecialties_new_2021, "Activity_type")
summary_education <- create_summary(subspecialties_new_2021, "Category")  # Investigator Educational Achievement

# Function to format tables before merging
format_table <- function(df, header_name) {
  df %>%
    mutate(Category_Group = header_name) %>%  # Add a column for subheading
    dplyr::select(Category_Group, Category, 
           Total_Grants, Unique_Investigators, Grants_Per_Investigator,
           Total_Cost_Adjusted, Funding_Per_Grant, Funding_Per_Investigator,
           Average_DALYs, Average_DALYs_Female, Percent_DALYs_Female,
           Cost_Per_DALY, Cost_Per_Female_DALY)  # NEW COLUMN ORDER
}

# Format each summary table (ensuring they remain sorted by Total Funding)
summary_disease_formatted <- format_table(summary_disease, "Funding by Disease Category")
summary_department_formatted <- format_table(summary_department, "Funding by Department")
summary_gender_formatted <- format_table(summary_gender, "Funding by Gender of Recipient")
summary_activity_formatted <- format_table(summary_activity, "Funding by Grant Type")
summary_education_formatted <- format_table(summary_education, "Funding by Investigator Educational Achievement")

# Combine all tables into one dataframe
compiled_summary_table <- bind_rows(
  summary_disease_formatted,
  summary_department_formatted,
  summary_gender_formatted,
  summary_activity_formatted,
  summary_education_formatted  # Added Investigator Educational Achievement
)

# Convert to a flextable for publication-ready formatting
compiled_summary_flextable <- flextable(compiled_summary_table) %>%
  merge_v(j = "Category_Group") %>%   # Merge subheading cells
  theme_booktabs() %>%                # Apply a clean format
  bold(j = "Category_Group") %>%       # Bold subheading rows
  autofit() %>%                        # Adjust column width
  set_caption("Table 1: Summary of Funding by Disease Category, Department, Gender, Grant Type, and Investigator Educational Achievement (Sorted by Total Funding)")  # Add header caption

# Print the table in RStudio viewer
compiled_summary_flextable

# Save as a Word document or HTML for publishing
save_as_docx(compiled_summary_flextable, path = "Compiled_Summary_Table.docx")
save_as_html(compiled_summary_flextable, path = "Compiled_Summary_Table.html")





# Table 1: Cost ####
# Function to format tables before merging
format_table_cost <- function(df, header_name) {
  df %>%
    mutate(Category_Group = header_name) %>%  # Add a column for subheading
    dplyr::select(Category_Group, Category, 
           Total_Grants, Unique_Investigators, Grants_Per_Investigator,
           Total_Cost_Adjusted, Funding_Per_Grant, Funding_Per_Investigator)  # NEW COLUMN ORDER
}

# Format each summary table (ensuring they remain sorted by Total Funding)
summary_disease_formatted_cost <- format_table_cost(summary_disease, "Funding by Disease Category")
summary_department_formatted_cost <- format_table_cost(summary_department, "Funding by Department")
summary_gender_formatted_cost <- format_table_cost(summary_gender, "Funding by Gender of Recipient")
summary_activity_formatted_cost <- format_table_cost(summary_activity, "Funding by Grant Type")
summary_education_formatted_cost <- format_table_cost(summary_education, "Funding by Investigator Educational Achievement")

# Combine all tables into one dataframe
compiled_summary_table_cost <- bind_rows(
  summary_disease_formatted_cost,
  summary_department_formatted_cost,
  summary_gender_formatted_cost,
  summary_activity_formatted_cost,
  summary_education_formatted_cost  # Added Investigator Educational Achievement
)

# Convert to a flextable for publication-ready formatting
compiled_summary_flextable_cost <- flextable(compiled_summary_table_cost) %>%
  merge_v(j = "Category_Group") %>%   # Merge subheading cells
  theme_booktabs() %>%                # Apply a clean format
  bold(j = "Category_Group") %>%       # Bold subheading rows
  autofit() %>%                        # Adjust column width
  set_caption("Table 1: Summary of Funding by Disease Category, Department, Gender, Grant Type, and Investigator Educational Achievement (Sorted by Total Funding)")  # Add header caption

# Print the table in RStudio viewer
compiled_summary_flextable_cost

# Save as a Word document or HTML for publishing
save_as_docx(compiled_summary_flextable_cost, path = "Compiled_Summary_Table_cost.docx")
save_as_html(compiled_summary_flextable_cost, path = "Compiled_Summary_Table_cost.html")

# Table 2: DALY ####
# Function to format tables before merging
format_table_daly <- function(df, header_name) {
  df %>%
    mutate(Category_Group = header_name) %>%  # Add a column for subheading
    dplyr::select(Category_Group, Category,
           Total_Cost_Adjusted,
           Average_DALYs, Average_DALYs_Female, Percent_DALYs_Female,
           Cost_Per_DALY, Cost_Per_Female_DALY)  # NEW COLUMN ORDER
}

# Format each summary table (ensuring they remain sorted by Total Funding)
summary_disease_formatted_daly <- format_table_daly(summary_disease, "Funding by Disease Category")
summary_department_formatted_daly <- format_table_daly(summary_department, "Funding by Department")
summary_gender_formatted_daly <- format_table_daly(summary_gender, "Funding by Gender of Recipient")
summary_activity_formatted_daly <- format_table_daly(summary_activity, "Funding by Grant Type")
summary_education_formatted_daly <- format_table_daly(summary_education, "Funding by Investigator Educational Achievement")

# Combine all tables into one dataframe
compiled_summary_table_daly <- bind_rows(
  summary_disease_formatted_daly,
  summary_department_formatted_daly,
  summary_gender_formatted_daly,
  summary_activity_formatted_daly,
  summary_education_formatted_daly  # Added Investigator Educational Achievement
)

# Convert to a flextable for publication-ready formatting
compiled_summary_flextable_daly <- flextable(compiled_summary_table_daly) %>%
  merge_v(j = "Category_Group") %>%   # Merge subheading cells
  theme_booktabs() %>%                # Apply a clean format
  bold(j = "Category_Group") %>%       # Bold subheading rows
  autofit() %>%                        # Adjust column width
  set_caption("Table 2: Summary of Funding by Disease Burden")  # Add header caption

# Print the table in RStudio viewer
compiled_summary_flextable_daly

# Save as a Word document or HTML for publishing
save_as_docx(compiled_summary_flextable_daly, path = "Compiled_Summary_Table_daly.docx")
save_as_html(compiled_summary_flextable_daly, path = "Compiled_Summary_Table_daly.html")

create_summary <- function(df, group_col) {
  df %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      Total_Grants = n(),  # Count the number of grants in each category
      Unique_Investigators = n_distinct(`Contact PI Person ID`),  # Count unique investigators
      Total_Cost_Adjusted = sum(`Total Cost Adjusted`, na.rm = TRUE),
      Average_DALYs = mean(Total_DALYs, na.rm = TRUE),
      Average_DALYs_Female = mean(Female_DALYs, na.rm = TRUE)
    ) %>%
    mutate(
      Grants_Per_Investigator = Total_Grants / Unique_Investigators,  # NEW METRIC
      Funding_Per_Grant = Total_Cost_Adjusted / Total_Grants,
      Funding_Per_Investigator = Total_Cost_Adjusted / Unique_Investigators,
      Cost_Per_DALY = Total_Cost_Adjusted / Average_DALYs,
      Percent_DALYs_Female = (Average_DALYs_Female / Average_DALYs) * 100,
      Cost_Per_Female_DALY = Cost_Per_DALY * (Percent_DALYs_Female / 100)
    ) %>%
    rename(Category = .data[[group_col]]) %>%
    arrange(desc(Total_Cost_Adjusted))  # Sort by highest funding
}

# Generate individual tables for each category
summary_disease <- create_summary(subspecialties_new_2021, "Manual Categorization")
summary_department <- create_summary(subspecialties_new_2021, "Department")
summary_gender <- create_summary(subspecialties_new_2021, "Gender")
summary_activity <- create_summary(subspecialties_new_2021, "Activity_type")
summary_education <- create_summary(subspecialties_new_2021, "Category")  # Investigator Educational Achievement

# Function to format tables before merging
format_table <- function(df, header_name) {
  df %>%
    mutate(Category_Group = header_name) %>%  # Add a column for subheading
    dplyr::select(Category_Group, Category, 
           Total_Grants, Unique_Investigators, Grants_Per_Investigator,
           Total_Cost_Adjusted, Funding_Per_Grant, Funding_Per_Investigator,
           Average_DALYs, Average_DALYs_Female, Percent_DALYs_Female,
           Cost_Per_DALY, Cost_Per_Female_DALY)  # NEW COLUMN ORDER
}

# Format each summary table (ensuring they remain sorted by Total Funding)
summary_disease_formatted <- format_table(summary_disease, "Funding by Disease Category")
summary_department_formatted <- format_table(summary_department, "Funding by Department")
summary_gender_formatted <- format_table(summary_gender, "Funding by Gender of Recipient")
summary_activity_formatted <- format_table(summary_activity, "Funding by Grant Type")
summary_education_formatted <- format_table(summary_education, "Funding by Investigator Educational Achievement")

# Combine all tables into one dataframe
compiled_summary_table <- bind_rows(
  summary_disease_formatted,
  summary_department_formatted,
  summary_gender_formatted,
  summary_activity_formatted,
  summary_education_formatted  # Added Investigator Educational Achievement
)

# Convert to a flextable for publication-ready formatting
compiled_summary_flextable <- flextable(compiled_summary_table) %>%
  merge_v(j = "Category_Group") %>%   # Merge subheading cells
  theme_booktabs() %>%                # Apply a clean format
  bold(j = "Category_Group") %>%       # Bold subheading rows
  autofit() %>%                        # Adjust column width
  set_caption("Table 1: Summary of Funding by Disease Category, Department, Gender, Grant Type, and Investigator Educational Achievement (Sorted by Total Funding)")  # Add header caption

# Print the table in RStudio viewer
compiled_summary_flextable

# Save as a Word document or HTML for publishing
save_as_docx(compiled_summary_flextable, path = "Compiled_Summary_Table.docx")
save_as_html(compiled_summary_flextable, path = "Compiled_Summary_Table.html")

# Table 3: Cost 1985+ ####
# Function to create summary tables for different categories, sorted by total funding
create_summary_nodaly <- function(df, group_col) {
  df %>%
    group_by(.data[[group_col]]) %>%
    summarise(
      Total_Grants = n(),  # Count the number of grants in each category
      Unique_Investigators = n_distinct(`Contact PI Person ID`),  # Count unique investigators
      Total_Cost_Adjusted = sum(`Total Cost Adjusted`, na.rm = TRUE)) %>%
    mutate(
      Grants_Per_Investigator = Total_Grants / Unique_Investigators,  # NEW METRIC
      Funding_Per_Grant = Total_Cost_Adjusted / Total_Grants,
      Funding_Per_Investigator = Total_Cost_Adjusted / Unique_Investigators
    ) %>%
    rename(Category = .data[[group_col]]) %>%
    arrange(desc(Total_Cost_Adjusted))  # Sort by highest funding
}

# Generate individual tables for each category
summary_department_all <- create_summary_nodaly(subspecialties_new, "Department")
summary_gender_all <- create_summary_nodaly(subspecialties_new, "Gender")
summary_activity_all <- create_summary_nodaly(subspecialties_new, "Activity_type")
summary_education_all <- create_summary_nodaly(subspecialties_new, "Category")  # Investigator Educational Achievement

# Now, wecreate the updated table 

# Function to format tables before merging
format_table_cost <- function(df, header_name) {
  df %>%
    mutate(Category_Group = header_name) %>%  # Add a column for subheading
    dplyr::select(Category_Group, Category, 
           Total_Grants, Unique_Investigators, Grants_Per_Investigator,
           Total_Cost_Adjusted, Funding_Per_Grant, Funding_Per_Investigator)  # NEW COLUMN ORDER
}

# Format each summary table (ensuring they remain sorted by Total Funding)
summary_department_formatted_cost_all <- format_table_cost(summary_department_all, "Funding by Department")
summary_gender_formatted_cost_all <- format_table_cost(summary_gender_all, "Funding by Gender of Recipient")
summary_activity_formatted_cost_all <- format_table_cost(summary_activity_all, "Funding by Grant Type")
summary_education_formatted_cost_all <- format_table_cost(summary_education_all, "Funding by Investigator Educational Achievement")

# Combine all tables into one dataframe
compiled_summary_table_cost_all <- bind_rows(
  summary_department_formatted_cost_all,
  summary_gender_formatted_cost_all,
  summary_activity_formatted_cost_all,
  summary_education_formatted_cost_all  # Added Investigator Educational Achievement
)

# Convert to a flextable for publication-ready formatting
compiled_summary_flextable_cost_all <- flextable(compiled_summary_table_cost_all) %>%
  merge_v(j = "Category_Group") %>%   # Merge subheading cells
  theme_booktabs() %>%                # Apply a clean format
  bold(j = "Category_Group") %>%       # Bold subheading rows
  autofit() %>%                        # Adjust column width
  set_caption("Table 1a: Summary of 1985+ Funding by Disease Category, Department, Gender, Grant Type, and Investigator Educational Achievement (Sorted by Total Funding)")  # Add header caption

# Print the table in RStudio viewer
compiled_summary_flextable_cost_all

# Save as a Word document or HTML for publishing
save_as_docx(compiled_summary_flextable_cost_all, path = "Compiled_Summary_Table_cos_all.docx")
save_as_html(compiled_summary_flextable_cost_all, path = "Compiled_Summary_Table_cost_all.html")






# Multivariable analysis adjusting for surgical specialty, geography, investigator sex, and degree ####
# Load required libraries
library(dplyr)
library(gtsummary)
library(flextable)
library(MASS)  # For glm.nb

# Define U.S. Census Bureau regions
regions <- data.frame(
  state_abbr = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"),
  region = c("South", "West", "West", "South", "West", "West", "Northeast", "South", "South", "South", "South", "West", "West", "Midwest", "Midwest", "Midwest", "Midwest", "South", "South", "Northeast", "South", "Northeast", "Midwest", "Midwest", "South", "Midwest", "West", "Midwest", "West", "Northeast", "Northeast", "West", "Northeast", "South", "Midwest", "Midwest", "South", "West", "Northeast", "Northeast", "South", "Midwest", "South", "South", "West", "Northeast", "South", "West", "Northeast", "South", "West"),
  stringsAsFactors = FALSE
)

# Prepare data for Total Cost Adjusted (Gamma GLM)
cost_data <- subspecialties_new %>%
  left_join(regions, by = c("Organization State" = "state_abbr")) %>%
  dplyr::select(
    `Total Cost Adjusted`,  # Outcome variable
    Department,             # Predictor
    region,                 # Predictor
    Gender,                 # Predictor
    Category                # Predictor
  ) %>%
  mutate(
    `Total Cost Adjusted` = as.numeric(`Total Cost Adjusted`),
    Department = relevel(factor(Department), ref = "SURGERY"),  # Reference: SURGERY
    region = relevel(factor(region), ref = "Midwest"),          # Reference: Midwest
    Gender = factor(Gender, levels = c("Male", "Female")),      # Reference: Male
    Category = relevel(factor(Category, levels = c("MD_only", "PhD_only", "MDPhD", "Others"), 
                              labels = c("MD", "PhD", "MD/PhD", "Other")), ref = "PhD")  # Reference: PhD
  ) %>%
  filter(complete.cases(.), `Total Cost Adjusted` > 0)  # Gamma requires positive values

# Prepare data for Number of Grants (negative binomial regression)
grants_data <- subspecialties_new %>%
  left_join(regions, by = c("Organization State" = "state_abbr")) %>%
  group_by(Department, region, Gender, Category) %>%
  summarise(Number_of_Grants = n(), .groups = "drop") %>%  # Count grants per combination
  mutate(
    Department = relevel(factor(Department), ref = "SURGERY"),  # Reference: SURGERY
    region = relevel(factor(region), ref = "Midwest"),          # Reference: Midwest
    Gender = factor(Gender, levels = c("Male", "Female")),      # Reference: Male
    Category = relevel(factor(Category, levels = c("MD_only", "PhD_only", "MDPhD", "Others"), 
                              labels = c("MD", "PhD", "MD/PhD", "Other")), ref = "PhD")  # Reference: PhD
  ) %>%
  filter(complete.cases(.))

# Fit the models
cost_model <- glm(`Total Cost Adjusted` ~ Department + region + Gender + Category, 
                  family = Gamma(link = "log"), 
                  data = cost_data)

grants_model <- glm.nb(Number_of_Grants ~ Department + region + Gender + Category, 
                       data = grants_data)

# Create individual tables with gtsummary
cost_table <- tbl_regression(
  cost_model,
  exponentiate = TRUE,  # Show IRRs for Gamma GLM
  label = list(
    Department ~ "Department",
    region ~ "Region",
    Gender ~ "Investigator Sex",
    Category ~ "Degree"
  )
) %>%
  bold_p(t = 0.05)

grants_table <- tbl_regression(
  grants_model,
  exponentiate = TRUE,  # Show IRRs for negative binomial
  label = list(
    Department ~ "Department",
    region ~ "Region",
    Gender ~ "Investigator Sex",
    Category ~ "Degree"
  )
) %>%
  bold_p(t = 0.05)

# Combine the tables side by side
combined_table <- tbl_merge(
  tbls = list(cost_table, grants_table),
  tab_spanner = c("**Total Cost Adjusted (IRR)**", "**Number of Grants (IRR)**")
) %>%
  as_flex_table() %>%  # Convert to flextable for formatting
  set_caption("Table 6: Multivariable Analysis of Total Cost Adjusted and Number of Grants (1985-2024)") %>%
  add_footer_lines("Note: Adjusted for department, region, sex, and degree. Reference levels: Department = SURGERY, Region = Midwest, Gender = Male, Degree = PhD. Total Cost Adjusted uses Gamma GLM; Number of Grants uses negative binomial regression. IRR > 1 indicates higher cost or more grants relative to the reference; IRR < 1 indicates lower cost or fewer grants. For example, IRR = 0.9 means 10% lower cost or grants, while IRR = 0.8 means 20% lower.") %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header")

# Print the table
print(combined_table)

# Save as Word document
save_as_docx(combined_table, path = "combined_multivariable_analysis_gamma_nb.docx")

