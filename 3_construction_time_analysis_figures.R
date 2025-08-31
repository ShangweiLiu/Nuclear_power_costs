rm(list=ls(all=TRUE)); cat("\014") 
if(!require(pacman)) install.packages('pacman')
pacman::p_load(ggplot2, dplyr,  ggrepel, readr, tidyr, readxl,xlsx,writexl,modelsummary,sandwich,clubSandwich)    


file_path <- "merged_data.xlsx"
merged_data <- read_excel(file_path, sheet = "Merged_Datasets") 
US_FR_SK_data <- read_excel(file_path, sheet = "US_FR_SK_data") 

file_path2 <- "raw_data/Global-Nuclear-Power-Tracker-July-2024.xlsx"
GEM_nuclear <- read_excel(file_path2, sheet = "Data")

units_filtered <- GEM_nuclear %>%
  filter(Status %in% c("operating")) %>%
  dplyr::select(Country_Area, Capacity_MW, Start_Year, Retirement_Year) %>%
  mutate(
    Start_Year = as.numeric(Start_Year),
    Retirement_Year = ifelse(is.na(Retirement_Year), 2024, as.numeric(Retirement_Year))
  )

expanded_units <- units_filtered %>%
  rowwise() %>%
  mutate(years_operating = list(seq(Start_Year, Retirement_Year))) %>%
  unnest(years_operating) %>%
  dplyr::select(Country_Area, years_operating, Capacity_MW)

#Calculate running capacity by year and country
total_capacity_by_year_country <- expanded_units %>%
  group_by(year = years_operating, Country_Area) %>%
  dplyr::summarize(Total_Capacity = sum(Capacity_MW, na.rm = TRUE)) %>%
  ungroup()

top_countries <- total_capacity_by_year_country %>%
  filter(year == 2024) %>%
  arrange(desc(Total_Capacity)) %>%
  slice_head(n = 6) %>%
  pull(Country_Area)
top_countries <- c(top_countries, "Japan")

GEM_nuclear_operated <- GEM_nuclear %>%
  filter(Status %in% c("operating", "retired")) %>%
  mutate(
    Construction_Start_Date = as.Date(`Construction Start Date`),
    Commercial_Operation_Date = as.Date(`Commercial Operation Date`)
  ) %>%
  mutate(
    Construction_Time_Month = as.numeric(difftime(Commercial_Operation_Date, Construction_Start_Date, units = "days")) / 30.44 #30.44 is the average number of days in a month
  )%>%
  mutate(Country_Group = ifelse(Country_Area %in% top_countries, Country_Area, "Rest of World"))


custom_colors <- c(
  "China" = "#DC0000",  # Replace with actual country names
  "United States" = "#CBD5E8",  # Replace with actual country names
  "France" = "#CAB2D6",  # Replace with actual country names
  "Russia" = "#FDCDAC",  # Replace with actual country names
  "South Korea" = "#F1E2CC",  # Replace with actual country names
  "Canada" = "#E6F5C9",  # Replace with actual country names
  "Japan" = "#B3E2CD",
  "Rest of World" = "#CCCCCC"
)

ggplot(data = GEM_nuclear_operated,aes(x = Commercial_Operation_Date, y = Construction_Time_Month,color = Country_Group))+
  geom_point()+
  geom_smooth(method = "lm", se = FALSE) + 
  scale_color_manual(values = custom_colors)+
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = rel(1)),  # Axis lines in black with specified size
    axis.text = element_text(color = "black", size = rel(1)),  # Axis ticks in black with specified size
    axis.title = element_text(color = "black", size = rel(1)), # Axis titles in black with specified size
    axis.ticks = element_line(color = "black", size = rel(1)),
    panel.grid = element_blank(),  # Remove grid lines
    legend.position = c(0.1, 0.9),  # Top-left corner inside the plot
    legend.justification = c("left", "top"),  # Adjust the anchor point
    legend.title = element_blank(),
    legend.background = element_blank(), # Semi-transparent white background for the legend 
    legend.box.background = element_blank(),
    axis.title.x = element_blank()# Optional: border around the legend
  )+
  labs(
    y = "Construction Time (Months)",
  )

ggsave(filename = "figures/global_constuction_time_all.pdf",width = 6,height = 6)



merged_data_long <- merged_data %>%
  filter(Status == "operating") %>%
  select(Unit_Name,
         Construction_Start_Date,
         Commercial_Operation_Date,First_Criticality_Date,
         Initial_Planned_Construction_Time_Month,
         Actual_Construction_Time_Month,
         Model) %>%
  pivot_longer(cols = c(Initial_Planned_Construction_Time_Month, Actual_Construction_Time_Month),
               names_to = "Construction_Time_Type",
               values_to = "Construction_Time_Month")

color_model <- c("AP/CAP" = "#1A9993", "CANDU 6" = "#FD8CC1", "CNP" = "#FFBB78",
                 "CPR/ACPR" = "#526E2D","EPR" = "#71D0F5", "HPR" = "#C80813",
                 "M310" = "#AD8BC9", "VVER" = "#A8786E",
                 "CP0" = "#6388B4","CP1" = "#FFAE34", "CP2" = "#EF6F6A",
                 "P4" = "#8CC2CA", "P'4" = "purple", "N4" = "#55AD89",
                 "B&W" = "#439EB7","CE" = "#E28B55","WH" = "#DCB64D","BWR" = "#835B82",
                 "NA/others" = "grey")


ggplot(merged_data_long, aes(x = reorder(Unit_Name, Commercial_Operation_Date), y = Construction_Time_Month, color = Model)) +
  geom_point(aes(shape = Construction_Time_Type), size = 3, alpha = 1) +
  geom_line(aes(group = interaction(Unit_Name, Model)), linetype = "dashed", alpha = 1) +
  scale_color_manual( values = color_model ) +
  labs(#x = "Unit Name (Ordered by Construction Start Date)",
    y = "Construction Time (Months)",
    color = "Model Series",
    shape = "Construction Time Type") +
  theme_minimal() +
  scale_y_continuous(limits = c(0,120) )+
  theme(
    axis.line = element_line(color = "black", size = rel(1)),  # Axis lines in black with specified size
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, color = "black", size = rel(0.9)),  # Rotated and smaller x-axis text
    axis.text.y = element_text(color = "black", size = rel(1)),  # y-axis ticks in black with specified size
    axis.title = element_text(color = "black", size = rel(1)), # Axis titles in black with specified size
    axis.ticks = element_line(color = "black", size = rel(1)),
    legend.text = element_text(color = "black", size = rel(1)), 
    panel.grid = element_blank()  # Remove grid lines
  )+
  scale_shape_manual(
    values = c("Actual_Construction_Time_Month" = 1, "Initial_Planned_Construction_Time_Month" = 0),  # Customize shapes: 17 = triangle, 16 = circle
    labels = c("Actual_Construction_Time_Month" = "Actual", "Initial_Planned_Construction_Time_Month" = "Expected")  # Rename status labels
  )

ggsave(filename = "figures/Construction_time_all_units.pdf",width = 13,height = 7.5)

date_cols <- c("Construction_Start_Date","Dome_lift_date",
               "Cold_test_date","Commercial_Operation_Date")


merged_data_stage_figure <- merged_data %>%
  filter(Status == "operating")%>% 
  mutate(
    Construction_Start_Date = as.Date(Construction_Start_Date),
    Dome_lift_date = as.Date(Dome_lift_date),
    Cold_test_date = as.Date(Cold_test_date),
    Commercial_Operation_Date = as.Date(Commercial_Operation_Date)
  )

# Calculate the duration of each period
merged_data_stage_figure <- merged_data_stage_figure %>%
  mutate(
    Construction_period_days = as.numeric(Dome_lift_date - Construction_Start_Date),
    Installation_period_days = as.numeric(Cold_test_date - Dome_lift_date),
    Test_period_days = as.numeric(Commercial_Operation_Date - Cold_test_date),
    
    # Handle NAs by creating combined periods
    Construction_Installation_period = ifelse(is.na(Dome_lift_date), 
                                              as.numeric(Cold_test_date - Construction_Start_Date), 
                                              NA),
    Installation_Test_period = ifelse(is.na(Cold_test_date), 
                                      as.numeric(Commercial_Operation_Date - Dome_lift_date), 
                                      NA),
    All_Construction_period = as.numeric(Commercial_Operation_Date - Construction_Start_Date)
  )

merged_data_stage_figure <- merged_data_stage_figure %>%
  mutate(
    Construction_period_days = ifelse(is.na(Construction_period_days), Construction_Installation_period, Construction_period_days),
    Installation_period_days = ifelse(is.na(Installation_period_days), Installation_Test_period, Installation_period_days),
    Test_period_days = ifelse(is.na(Test_period_days), NA, Test_period_days)
  )

# Reverse the order of Unit_Name based on Commercial_Operation_Date
merged_data_stage_figure <- merged_data_stage_figure %>%
  arrange(Construction_Start_Date) %>%
  mutate(Unit_Name = factor(Unit_Name, levels = rev(Unit_Name)))

ggplot(merged_data_stage_figure) +
  geom_segment(aes(y = Unit_Name, yend = Unit_Name, 
                   x = Construction_Start_Date, xend = Dome_lift_date, color = "Construction Period"), size = 1) +
  geom_segment(aes(y = Unit_Name, yend = Unit_Name, 
                   x = Dome_lift_date, xend = Cold_test_date, color = "Installation Period"), size = 1) +
  geom_segment(aes(y = Unit_Name, yend = Unit_Name, 
                   x = Cold_test_date, xend = Commercial_Operation_Date, color = "Test Period"), size = 1) +
  
  # Handle cases with missing dates
  geom_segment(aes(y = Unit_Name, yend = Unit_Name, 
                   x = Construction_Start_Date, xend = Commercial_Operation_Date, color = "All Construction Period"), size = 1, 
               data = subset(merged_data_stage_figure, is.na(Dome_lift_date) & is.na(Cold_test_date))) +
  
  geom_segment(aes(y = Unit_Name, yend = Unit_Name, 
                   x = Dome_lift_date, xend = Commercial_Operation_Date, color = "Installation_Test Period"), size = 1, 
               data = subset(merged_data_stage_figure, is.na(Cold_test_date))) +
  
  # Add vertical line for Fukushima accident on 2011-03-11
  geom_vline(xintercept = as.Date("2011-03-11"), linetype = "dotted", color = "black", size = 0.5) +
  #annotate("text", x = as.Date("2011-03-11"), y = 1, label = "Fukushima Accident", vjust = 1.5, angle = 90, size = 3.5) +
  annotate("text", x = as.Date("2011-03-11"), y = 38, label = "Fukushima Accident", angle = 90, vjust = 1.5, size = 4, hjust = -0.5) +
  
  # Customize labels and legend inside
  labs(y = "Unit Name", x = "Dates", color = "Periods") +
  scale_color_manual(values = c("Construction Period" = "#E89242", 
                                "Installation Period" = "#69C8EC", 
                                "Test Period" = "#FB6467",
                                "Installation_Test Period" = "#E762D7",
                                "All Construction Period" = "#526E2D"),
                     labels = c("Construction Period" = "Construction Period", 
                                "Installation Period" = "Installation Period", 
                                "Test Period" = "Test Period",
                                "Installation_Test Period" = "Installation&Test Period",
                                "All Construction Period" = "All Construction Periods")  # New label for All Construction Period
  ) +
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = rel(1)),  # Axis lines in black with specified size
    axis.text = element_text(color = "black", size = rel(1)),  # Axis ticks in black with specified size
    axis.title = element_blank(), # Axis titles in black with specified size
    axis.ticks = element_line(color = "black", size = rel(1)),
    legend.text =  element_text(color = "black", size = rel(1)), 
    legend.title = element_blank(),
    #panel.grid = element_blank() ,
    legend.position = c(0.2, 0.15),  # Position legend inside plot
    legend.background = element_rect(fill = alpha("white", 0.8))
  ) 

ggsave(file = "figures/construction_stages.pdf",height = 12,width = 9)



# Rank plants by Construction_Start_Date within each group of No and Construction_Phase
merged_data_twin_units <- merged_data %>%
  filter(Status == "operating")%>% 
  group_by(No, Construction_Phase) %>%
  mutate(plant_order_in_phase = rank(Construction_Start_Date, ties.method = "first")) %>%
  ungroup()  # Ungroup after mutation


ggplot(data = merged_data_twin_units %>% filter(plant_order_in_phase%in%c(1,2)), aes(x = factor(plant_order_in_phase), y = Actual_Construction_Time_Month)) +
  geom_boxplot(aes(group = plant_order_in_phase), outlier.shape = NA) +  # Boxplot without outlier points
  geom_jitter(aes(), width = 0.1, size = 2, alpha = 0.7) +  # Jitter points for better visibility
  labs(
    x = "Construction Start Order (1 = First, 2 = Second)",
    y = "Actual Construction Time (Months)",
    #title = "Actual Construction Time by Plant Order in Phase"
  ) +
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black"),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    legend.position = "none"
  )

ggsave(file = "figures/first_vs_second_units.pdf",height = 8/1.5,width = 9/1.5)


# Prepare the data: select the first and second plants in each group
paired_data <- merged_data_twin_units %>%
  filter(plant_order_in_phase %in% c(1, 2)) %>%
  select(No, Construction_Phase, plant_order_in_phase, Actual_Construction_Time_Month) %>%
  spread(plant_order_in_phase, Actual_Construction_Time_Month, sep = "_") %>%
  rename(first_plant_time = plant_order_in_phase_1, second_plant_time = plant_order_in_phase_2) %>%
  filter(!is.na(first_plant_time), !is.na(second_plant_time))  # Ensure no missing values

# Perform a paired t-test
t_test_result <- t.test(paired_data$first_plant_time, paired_data$second_plant_time, paired = TRUE)

# View the result
t_test_result



calculate_cumulative_before <- function(data, date_col, group_cols) {
  data %>%
    arrange(!!sym(date_col)) %>%
    group_by(across(all_of(group_cols))) %>%
    mutate(cumulative_units_before = lag(cumsum(!is.na(!!sym(date_col))), default = 0),
           cumulative_capacity_before = lag(cumsum(Capacity_MW), default = 0)) %>%
    ungroup()
}


merged_data <- merged_data %>%
  filter( Status == "operating" &Model != "CANDU 6") %>% #CANDU 6, Qinshan 3-1 and 3-2 did not follow the three-stage process
  
  # Total cumulative units/capacity before this unit
  calculate_cumulative_before("Construction_Start_Date", c()) %>%
  rename(cumulative_units_before_construction_start = cumulative_units_before,
         cumulative_capacity_before_construction_start = cumulative_capacity_before) %>%
  calculate_cumulative_before("Commercial_Operation_Date", c()) %>%
  rename(cumulative_units_before_commercial_operation = cumulative_units_before,
         cumulative_capacity_before_commercial_operation = cumulative_capacity_before) %>%
  
  # Cumulative units/capacity in the same model series
  calculate_cumulative_before("Construction_Start_Date", c("Model")) %>%
  rename(cumulative_units_model_series_before_construction_start = cumulative_units_before,
         cumulative_capacity_model_series_before_construction_start = cumulative_capacity_before) %>%
  calculate_cumulative_before("Commercial_Operation_Date", c("Model")) %>%
  rename(cumulative_units_model_series_before_commercial_operation = cumulative_units_before,
         cumulative_capacity_model_series_before_commercial_operation = cumulative_capacity_before) %>%
  
  # Cumulative units/capacity using the same construction company
  calculate_cumulative_before("Construction_Start_Date", c("Nuclear_island_construction_company")) %>%
  rename(cumulative_units_construction_company_before_construction_start = cumulative_units_before,
         cumulative_capacity_construction_company_before_construction_start = cumulative_capacity_before) %>%
  calculate_cumulative_before("Commercial_Operation_Date", c("Nuclear_island_construction_company")) %>%
  rename(cumulative_units_construction_company_before_commercial_operation = cumulative_units_before,
         cumulative_capacity_construction_company_before_commercial_operation = cumulative_capacity_before) %>%
  
  # Cumulative units/capacity using the same installation company
  calculate_cumulative_before("Construction_Start_Date", c("Nuclear_island_installation_company")) %>%
  rename(cumulative_units_installation_company_before_construction_start = cumulative_units_before,
         cumulative_capacity_installation_company_before_construction_start = cumulative_capacity_before) %>%
  calculate_cumulative_before("Commercial_Operation_Date", c("Nuclear_island_installation_company")) %>%
  rename(cumulative_units_installation_company_before_commercial_operation = cumulative_units_before,
         cumulative_capacity_installation_company_before_commercial_operation = cumulative_capacity_before) %>%
  
  # Cumulative units/capacity in the same model series and using the same installation company
  calculate_cumulative_before("Construction_Start_Date", c("Model", "Nuclear_island_installation_company")) %>%
  rename(cumulative_units_model_installation_before_construction_start = cumulative_units_before,
         cumulative_capacity_model_installation_before_construction_start = cumulative_capacity_before) %>%
  calculate_cumulative_before("Commercial_Operation_Date", c("Model", "Nuclear_island_installation_company")) %>%
  rename(cumulative_units_model_installation_before_commercial_operation = cumulative_units_before,
         cumulative_capacity_model_installation_before_commercial_operation = cumulative_capacity_before)

Structural_construction_model1 <- lm(Structural_construction_stage_days ~ Capacity_MW +
                                       cumulative_units_before_construction_start ,data = merged_data)

Structural_construction_model2 <- lm(Structural_construction_stage_days ~ Capacity_MW +
                                       cumulative_units_construction_company_before_construction_start ,data = merged_data)


Structural_construction_model3 <- lm(Structural_construction_stage_days ~ Capacity_MW +
                                       cumulative_units_before_construction_start + 
                                       cumulative_units_construction_company_before_construction_start +
                                       cumulative_units_before_construction_start * cumulative_units_construction_company_before_construction_start,
                                     data = merged_data)

Structural_construction_model4 <- lm(Structural_construction_stage_days ~ Capacity_MW +
                                       cumulative_units_construction_company_before_construction_start +
                                       Nuclear_island_construction_company + 
                                       Nuclear_island_construction_company * cumulative_units_construction_company_before_construction_start,
                                     data = merged_data)

Equipment_installation_model1 <- lm(Equipment_installation_stage_days ~ Capacity_MW + 
                                      cumulative_units_before_construction_start, 
                                    data = merged_data)

Equipment_installation_model2 <- lm(Equipment_installation_stage_days ~ Capacity_MW + 
                                      cumulative_units_installation_company_before_construction_start, 
                                    data = merged_data)

Equipment_installation_model3 <- lm(Equipment_installation_stage_days ~ Capacity_MW + 
                                      cumulative_units_before_construction_start + 
                                      cumulative_units_installation_company_before_construction_start + 
                                      cumulative_units_before_construction_start * cumulative_units_installation_company_before_construction_start, 
                                    data = merged_data)

Equipment_installation_model4 <- lm(Equipment_installation_stage_days ~ Capacity_MW + 
                                      cumulative_units_installation_company_before_construction_start + 
                                      Nuclear_island_installation_company + 
                                      Nuclear_island_installation_company * cumulative_units_installation_company_before_construction_start, 
                                    data = merged_data)


