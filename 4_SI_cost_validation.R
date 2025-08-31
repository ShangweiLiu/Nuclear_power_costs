rm(list=ls(all=TRUE)); cat("\014") 
if(!require(pacman)) install.packages('pacman')
pacman::p_load(ggplot2, dplyr,  ggrepel, readr, tidyr, readxl,xlsx,writexl,modelsummary,sandwich,clubSandwich)    

# Setup -------------------------------------------------------------------------------------

# clear variables in environment and script
rm(list=ls(all=TRUE)); cat("\014") 

# load packages 
if(!require(pacman)) install.packages('pacman') 
pacman::p_load(ggplot2, dplyr,  ggrepel, readr, tidyr, readxl,lubridate,ggbreak) 

file_path <- "raw_data/China_nuclear_cost_datasets.xlsx"
plant_data <- read_excel(file_path, sheet = "01_Global_Tracker") %>% select(-Status,-Start_Year) %>% mutate(No = as.character(No))
cost_raw_data <- read_excel(file_path, sheet = "02_Cost_Raw") %>% mutate(No = as.character(No))
plant_info_raw <- read_excel(file_path, sheet = "03_Other_Info_Raw")%>% select(-Capacity_MW, -Model) %>% mutate(No = as.character(No))
construction_schedule <- read_excel(file_path, sheet = "04_Investment_Schedules")
price_index_df <- read_excel(file_path, sheet = "05_Price_Index")
annual_nuclear_investment <- read_excel(file_path, sheet = "07_Other_Chinese_Data")
annual_nuclear_investment$Year <- as.character(annual_nuclear_investment$Year)

file_path2 <- "merged_data.xlsx"
merged_data <- read_excel(file_path2, sheet = "Merged_Datasets") 

Median_criticality_to_operation <- 4 #existing average, months
Median_grid_to_operation <- 3 #existing average, months

calculate_investment_percentage <- function(Start_Date, End_Date, Type_used, construction_schedule) {
  Start_Date <- as.Date(Start_Date)
  End_Date <- as.Date(End_Date)
  #print(Start_Date)
  #print(End_Date)
  
  schedule <- construction_schedule %>% filter(Type == Type_used)
  total_days <- as.numeric(End_Date - Start_Date)
  
  # Initialize a dataframe to store daily investment percentages
  daily_investment <- data.frame(Date = seq.Date(Start_Date, End_Date, by = "day"), Investment_Percentage = 0)
  
  # Calculate investment percentages for each phase
  for (i in 1:nrow(schedule)) {
    
    start_day <- if (i == 1) 0 else floor(total_days * (as.numeric(sub("%", "", schedule$Percent_of_construction_time[i-1])) ))
    end_day <- floor(total_days * (as.numeric(sub("%", "", schedule$Percent_of_construction_time[i]))))
    
    days_in_phase <- end_day - start_day
    
    if (days_in_phase <= 0) {
      next
    }
    
    daily_percentage <- schedule$Investment_percentage_at_time[i] / days_in_phase
    
    phase_dates <- seq.Date(Start_Date + start_day, Start_Date + end_day - 1, by = "day")
    
    daily_investment$Investment_Percentage[daily_investment$Date %in% phase_dates] <- daily_percentage
  }
  
  
  # Summarize by year
  yearly_investment <- daily_investment %>%
    mutate(Year = format(Date, "%Y")) %>%
    group_by(Year) %>%
    summarise(Yearly_Investment_Percentage = sum(Investment_Percentage)) %>%
    mutate(Yearly_Investment_Percentage = Yearly_Investment_Percentage )  # Convert to percentage
  
  return(yearly_investment)
}




investment_schedule_all <- c("CNG-Unit2","Grubler_2010_main","Flat")
investment_end_date_all <- c("Commercial_Operation_Date","First_Criticality_Date","First_Grid_Connection") 
cumulative_index_column_all <- c ("Cumulative_CPI" )





yearly_average_investment_cost <- data.frame()

for (investment_schedule_used in investment_schedule_all) {
  for(investment_end_date in investment_end_date_all){
   
      
      column_name <- paste0("Nuclear_Power_Projects_Investment_1e8CNY")
      
      annual_nuclear_investment_used <- data.frame(
        Year = annual_nuclear_investment$Year,
        Annual_nuclear_investment = as.numeric(annual_nuclear_investment[[column_name]])
      )
      
      
      merged_data_operating <- merged_data %>%
        filter(Status %in% c("operating"))
      merged_data_operating <- merged_data_operating %>%
        rowwise() %>%
        mutate(
          yearly_investment = list(calculate_investment_percentage(Construction_Start_Date, !!sym(investment_end_date), Type_used = investment_schedule_used, construction_schedule)) ) %>%
        ungroup()
      
      
      merged_data_construction <- merged_data %>%
        filter(Status %in% c("construction")) %>%
        mutate(
          Final_unit_costs_yuan_per_kW = Initial_unit_costs_yuan_per_kW,
          Commercial_Operation_Date = Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month),
          First_Grid_Connection = Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month-Median_grid_to_operation),
          First_Criticality_Date = Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month-Median_criticality_to_operation),
          Commercial_Operation_Year = year(Commercial_Operation_Date))%>%
        rowwise() %>%
        mutate(
          yearly_investment = list(calculate_investment_percentage(Construction_Start_Date, !!sym(investment_end_date), Type_used = investment_schedule_used, construction_schedule)) 
        )%>%
        ungroup()
      
      
      merged_data_operating_construction <-  merged_data_operating %>%
        bind_rows(merged_data_construction)
      
      merged_data_operating_construction$Unit_ID <- paste0(merged_data_operating_construction$No,"_", merged_data_operating_construction$Unit_Name)
      
      
      yearly_investment_tidy <- merged_data_operating_construction %>%
        select(Unit_ID, Capacity_MW, yearly_investment,Final_unit_costs_yuan_per_kW) %>%  # Select relevant columns
        unnest(cols = c(yearly_investment)) %>%  # Unnest the yearly_investment list
        rename(Investment_Year = Year, Investment_Percentage = Yearly_Investment_Percentage)  %>% 
        mutate(yearly_unit_capacity_MW = Capacity_MW * Investment_Percentage/100,
               yearly_investment_unit_data = Capacity_MW * Investment_Percentage/100 * Final_unit_costs_yuan_per_kW * 1000
        ) %>%
        group_by(Investment_Year) %>%
        dplyr::summarize(yearly_total_capacity_MW = sum(yearly_unit_capacity_MW),
                         yearly_total_investment_unit_data = sum(yearly_investment_unit_data)) %>% 
        left_join(
          annual_nuclear_investment_used, by = c("Investment_Year" = "Year" )
        )  %>% 
        mutate(Annual_average_nuclear_cost_yuan_per_kW_NEA_annual = Annual_nuclear_investment *1e8/yearly_total_capacity_MW/1000,
               Annual_average_nuclear_cost_yuan_per_kW_unit_level = yearly_total_investment_unit_data/yearly_total_capacity_MW/1000) %>% 
        mutate(
          Investment_Year = Investment_Year,
          Investment_schedule = investment_schedule_used,
          Investment_end_date = investment_end_date
        ) %>% select(Investment_Year,Investment_schedule,Investment_end_date,yearly_total_capacity_MW,
                     Annual_average_nuclear_cost_yuan_per_kW_NEA_annual,
                     Annual_average_nuclear_cost_yuan_per_kW_unit_level)
      
      
      yearly_average_investment_cost <- yearly_average_investment_cost %>%
        bind_rows(yearly_investment_tidy)
      
      
  }
}




central_cost <- yearly_average_investment_cost %>%
  filter(
    Investment_schedule == "CNG-Unit2",
    Investment_end_date == "Commercial_Operation_Date"
  ) %>%
  select(Investment_Year, central_cost = Annual_average_nuclear_cost_yuan_per_kW_NEA_annual)


yearly_summary <- yearly_average_investment_cost %>%
  group_by(Investment_Year) %>%
  summarize(
    min_cost = min(Annual_average_nuclear_cost_yuan_per_kW_NEA_annual),
    max_cost = max(Annual_average_nuclear_cost_yuan_per_kW_NEA_annual),
    mean_cost = mean(Annual_average_nuclear_cost_yuan_per_kW_NEA_annual)
  ) %>%
  left_join(central_cost, by = "Investment_Year")

yearly_summary$Investment_Year <- as.integer(yearly_summary$Investment_Year)
yearly_summary$data_source <- "NEA_annual_investment"
yearly_summary_NEA_annual <- yearly_summary

central_cost <- yearly_average_investment_cost %>%
  filter(
    Investment_schedule == "CNG-Unit2",
    Investment_end_date == "Commercial_Operation_Date"
  ) %>%
  select(Investment_Year, central_cost = Annual_average_nuclear_cost_yuan_per_kW_unit_level)


yearly_summary <- yearly_average_investment_cost %>%
  group_by(Investment_Year) %>%
  summarize(
    min_cost = min(Annual_average_nuclear_cost_yuan_per_kW_unit_level),
    max_cost = max(Annual_average_nuclear_cost_yuan_per_kW_unit_level),
    mean_cost = mean(Annual_average_nuclear_cost_yuan_per_kW_unit_level)
  ) %>%
  left_join(central_cost, by = "Investment_Year")

yearly_summary$Investment_Year <- as.integer(yearly_summary$Investment_Year)
yearly_summary$data_source <- "Unit_level"

yearly_summary_all <- yearly_summary_NEA_annual %>%
  bind_rows(yearly_summary) %>%
  left_join(price_index_df,c("Investment_Year" = "Year"))  %>%
  mutate(
    min_cost = min_cost/Cumulative_CPI,
    max_cost = max_cost/Cumulative_CPI,
    mean_cost = mean_cost/Cumulative_CPI,
    central_cost = central_cost/Cumulative_CPI
  )

#save(yearly_summary_all,file = "yearly_average_investment_cost_summary.Rdata")



text_rel <-1
annual_investment_plot_2 <- ggplot(yearly_summary_all%>%filter(Investment_Year<2024), aes(x = Investment_Year, y = central_cost/1000, color = data_source, group = data_source)) +
  geom_line() +                # Line for central costs
  #geom_point(size = 3) +       # Points for central costs, a bit larger for better visibility
  geom_errorbar(aes(ymin = min_cost/1000, ymax = max_cost/1000), width = 0.2) +  # Error bars for min and max costs
  labs(#title = "Investment Year vs Central Cost with Min and Max Range",
    x = "Investment Year", y = "Annual unit investment costs, yuan/W, 2020 prices") +
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = rel(text_rel)),  
    axis.text = element_text(color = "black", size = rel(text_rel)),  
    axis.title = element_text(color = "black", size = rel(text_rel)), 
    axis.ticks = element_line(color = "black", size = rel(text_rel)),
    legend.title =  element_text(color = "black", size = rel(text_rel)), 
    legend.text =  element_text(color = "black", size = rel(text_rel)), 
    panel.grid = element_blank() , legend.position = c(0.6, 0.8),  
  )



years <- 1985:2024
merged_data <- merged_data %>%
  mutate(Construction_Start_Date = ymd(Construction_Start_Date),
         Commercial_Operation_Date = if_else(is.na(Commercial_Operation_Date), 
                                             ymd("2025-01-01"), 
                                             ymd(Commercial_Operation_Date)))

# Calculate under-construction capacity for each year
under_construction_capacity <- data.frame(Year = years)
annual_nuclear_investment$Year <- as.numeric(annual_nuclear_investment$Year)
under_construction_capacity$Total_Capacity_MW <- sapply(years, function(year) {
  # Filter plants that are under construction in the current year
  merged_data %>%
    filter(Construction_Start_Date <= ymd(paste0(year, "-12-31")) & 
             Commercial_Operation_Date >= ymd(paste0(year, "-01-01"))) %>%
    summarise(Total_Capacity = sum(Capacity_MW, na.rm = TRUE)) %>%
    pull(Total_Capacity)
})

yearly_investment <- yearly_investment_tidy %>% select(Year = Investment_Year,yearly_total_capacity_MW)
yearly_investment$Year <- as.numeric(yearly_investment$Year)
under_construction_capacity <- under_construction_capacity%>%
  left_join(annual_nuclear_investment )%>% 
  mutate(Nuclear_Power_Projects_Investment_Billion = Nuclear_Power_Projects_Investment_1e8CNY*1e2/1e3)%>% 
  select(Year,Total_Capacity_MW,Nuclear_Power_Projects_Investment_Billion )%>% 
  left_join(price_index_df)%>% 
  mutate(Nuclear_Power_Projects_Investment_Billion_adjusted = Nuclear_Power_Projects_Investment_Billion/Cumulative_CPI,
         test = Nuclear_Power_Projects_Investment_Billion_adjusted/Total_Capacity_MW*1000)%>%
  left_join(yearly_investment)

under_construction_capacity$ratio <- under_construction_capacity$Total_Capacity_MW/under_construction_capacity$yearly_total_capacity_MW
under_construction_capacity$yearly_costs <- under_construction_capacity$Nuclear_Power_Projects_Investment_Billion_adjusted/under_construction_capacity$yearly_total_capacity_MW 


# Load required libraries
# Load required libraries
library(ggplot2)
library(scales)
library(ggtext)  # For adding rich text formatting

# Create the plot
annual_investment_plot_1 <- ggplot(under_construction_capacity, aes(x = Year)) + 
  # Create the bar plot for Total Under-Construction Capacity (converted to GW)
  geom_bar(aes(y = Total_Capacity_MW ), stat = "identity", fill = "#7AA6DC", alpha = 0.7) + 
  # Add the bar plot for yearly_total_capacity_MW (converted to GW)
  geom_bar(aes(y = yearly_total_capacity_MW ), stat = "identity", fill = "#003C67", alpha = 0.5) + 
  # Create the line plot for Nuclear_Power_Projects_Investment_Billion
  geom_line(aes(y = Nuclear_Power_Projects_Investment_Billion_adjusted * 1000, color = "Investment"), size = 0.3) + 
  geom_point(aes(y = Nuclear_Power_Projects_Investment_Billion_adjusted * 1000, color = "Investment"), size = 0.5) + 
  # Add the labels with two-colored y-axis title
  labs(
    x = "Year", 
    y = "<span style='color:skyblue;'>Total Under-Construction Capacity (MW) </span><br><span style='color:blue;'>Weighted Under-Construction Capacity (MW)</span>") + 
  scale_y_continuous(
    # Set limits and labels for the first axis
    sec.axis = sec_axis(~ ./1000, name = "Annual Investment (Billion yuan, 2020 price)", 
                        labels = label_number(suffix = "B", prefix = ""))
  ) + 
  # Set the color for the line plot
  scale_color_manual(values = c("Investment" = "#CD534C")) + 
  # Customize the theme
  theme_minimal() + 
  theme(
    axis.title.y.left = element_markdown(size = rel(text_rel)),  # Enables rich text formatting
    axis.title.y.right = element_text(color = "#CD534C", size = rel(text_rel)),
    legend.position = "none"
  )+
  theme(
    axis.line = element_line(color = "black", size = rel(text_rel)),  
    axis.text = element_text(color = "black", size = rel(text_rel)),  
    axis.ticks = element_line(color = "black", size = rel(text_rel)),
    legend.title =  element_text(color = "black", size = rel(text_rel)), 
    legend.text =  element_text(color = "black", size = rel(text_rel)), 
    panel.grid = element_blank()  
  )



library(ggplot2)

# Rename the "Type" column with custom names if needed
construction_schedule_plot <- construction_schedule %>%
  mutate(Type = recode(Type,
                       "CNG-Unit2" = "CGN Presentation",
                       "Grubler_2010_main" = "Trapezoid"))  # Add more renaming as needed

# Create the plot
annual_investment_plot_3 <- ggplot(construction_schedule_plot %>% filter(Type %in% c("CGN Presentation","Trapezoid","Flat")), aes(x = Percent_of_construction_time, y = Investment_percentage_at_time/100, color = Type)) +
  geom_line(size = 0.5,linetype = "dotted") +  # Line plot
  geom_point(size = 1,alpha = 0.8) +  # Add points for better visibility
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent, limits = c(0,0.3)) +
  labs(
    #title = "Investment Percentage Over Construction Time",
    x = "Percent of Construction Time",
    y = "Investment Percentage",
    color = ""  # Custom legend title
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),  # Center and enlarge title
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12),
    legend.title = element_blank(), legend.position = c(0.85, 0.8),  
    legend.background = element_rect(fill = "white"),
    
  )




# Load required libraries
library(patchwork)

annual_investment_plot_1 <- annual_investment_plot_1 +
  labs(tag = "a") +  # Add the label "a"
  theme(
    plot.tag = element_text(face = "bold", size = 16)  # Make "a" bold
  )

# Adjust the second plot
annual_investment_plot_2 <- annual_investment_plot_2 +
  labs(tag = "c") +  
  theme(
    plot.tag = element_text(face = "bold", size = 16),  # Make "b" bold
    legend.title = element_blank()  # Remove the default legend title
  ) +
  scale_color_manual(
    values = c("NEA_annual_investment" = "#E18727", "Unit_level" = "#7876B1"),
    labels = c("NEA_annual_investment" = "NEA annual investment data", 
               "Unit_level" = "Unit-level estimates")  # Customize the legend labels
  )

annual_investment_plot_3 <- annual_investment_plot_3 +
  labs(tag = "b")+  # Add the label "b"
  theme(
    plot.tag = element_text(face = "bold", size = 16))

# Combine the plots vertically with patchwork
combined_plot <- (annual_investment_plot_1) / (annual_investment_plot_3)/  (annual_investment_plot_2)


# Display the combined plot
ggsave(combined_plot,file = "figures/SI_cost_comparison.pdf",height = 10,width = 7)

