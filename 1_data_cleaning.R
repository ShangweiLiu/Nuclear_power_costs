# Setup -------------------------------------------------------------------------------------
# clear variables in environment and script
rm(list=ls(all=TRUE)); cat("\014") 
# load packages 
if(!require(pacman)) install.packages('pacman') 
pacman::p_load(ggplot2, dplyr,  ggrepel, readr, tidyr, readxl, lubridate,writexl)  

exchange_rate_dollar_cny <- 6.90 #in 2020
dollar_2010_to_2020 <- 1.184703 #2010 dollars to 2020 dollars = 258.36/218.08, IMF


file_path <- "raw_data/China_nuclear_cost_datasets.xlsx"
plant_data <- read_excel(file_path, sheet = "01_Global_Tracker") %>% select(-Status,-Start_Year) %>% mutate(No = as.character(No))
cost_raw_data <- read_excel(file_path, sheet = "02_Cost_Raw") %>% mutate(No = as.character(No))
plant_info_raw <- read_excel(file_path, sheet = "03_Other_Info_Raw")%>% select(-Capacity_MW, -Model) %>% mutate(No = as.character(No))
construction_schedule <- read_excel(file_path, sheet = "04_Investment_Schedules")
price_index_df <- read_excel(file_path, sheet = "05_Price_Index")
occ_data_other_countries <- read_excel(file_path, sheet = "06_Lovering_Data")


file_path2 <- "raw_data/Global-Nuclear-Power-Tracker-July-2024.xlsx"
GEM_nuclear <- read_excel(file_path2, sheet = "Data")


calculate_investment_percentage <- function(Start_Date, End_Date) {
  Start_Date <- as.Date(Start_Date)
  End_Date <- as.Date(End_Date)
  
  schedule <- construction_schedule %>% filter(Type == 'CNG-Unit2')
  total_days <- as.numeric(End_Date - Start_Date)
  
  daily_investment <- data.frame(Date = seq.Date(Start_Date, End_Date, by = "day"), Investment_Percentage = 0)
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
  
 
  yearly_investment <- daily_investment %>%
    mutate(Year = format(Date, "%Y")) %>%
    group_by(Year) %>%
    summarise(Yearly_Investment_Percentage = sum(Investment_Percentage)) %>%
    mutate(Yearly_Investment_Percentage = Yearly_Investment_Percentage )  # Convert to percentage
  
  return(yearly_investment)
}


calculate_total_investment <- function(investment_data,interest_rate = 0.035) {
  investment_data %>%
    dplyr::mutate(
      sequential_year = dplyr::row_number() - 1,  
      investment_with_interest = (Yearly_Investment_Percentage / 100) * (1 + interest_rate)^sequential_year
    ) %>%
    dplyr::summarise(total_investment = sum(investment_with_interest)) %>%
    dplyr::pull(total_investment)
}



# Convert Dome_lift_date to Date format (assuming Excel date serial numbers)
plant_info_raw$Dome_lift_date <- as.Date(as.numeric(plant_info_raw$Dome_lift_date), origin = "1899-12-30")
plant_info_raw$Cold_test_date <- as.Date(as.numeric(plant_info_raw$Cold_test_date), origin = "1899-12-30")

cost_raw_data_initial <- cost_raw_data %>%
  filter(cost_notes == "initial")%>%
  rename(Initial_unit_costs_yuan_per_kW = Unit_costs_yuan_per_kW)%>%
  select("No", "Project_Name_CHN", "Construction_Phase","Initial_unit_costs_yuan_per_kW")

cost_raw_data_final <- cost_raw_data %>%
  filter(cost_notes == "final")%>%
  rename(Final_unit_costs_yuan_per_kW = Unit_costs_yuan_per_kW)%>%
  select("No", "Project_Name_CHN", "Construction_Phase","Final_unit_costs_yuan_per_kW")

# Merge the filtered data with gem_data
merged_data <- plant_data %>%
  left_join(cost_raw_data_initial, by = c("No", "Project_Name_CHN", "Construction_Phase"))%>%
  left_join(cost_raw_data_final, by = c("No", "Project_Name_CHN", "Construction_Phase"))%>%
  left_join(plant_info_raw, by = c("No", "Unit_Name","Project_Name_CHN", "Construction_Phase"))

merged_data <- merged_data %>%
  mutate(
    Construction_Start_Year = year(ymd(Construction_Start_Date)),
    Commercial_Operation_Year = year(ymd(Commercial_Operation_Date))
  )  

merged_data <- merged_data %>%
  filter(Status %in% c("construction" , "operating"))

grouped_data <- merged_data %>%
  filter(Status == "operating") %>%
  group_by(No, Construction_Phase) %>%
  dplyr::summarize(
    Earliest_Construction_Start_Date = min(ymd(Construction_Start_Date), na.rm = TRUE),
    Latest_Commercial_Operation_Date = max(ymd(Commercial_Operation_Date), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    Middle_Year = year(Earliest_Construction_Start_Date + 
                         (Latest_Commercial_Operation_Date - Earliest_Construction_Start_Date) / 2)
  )


grouped_data_construction <- merged_data %>%
  filter(Status == "construction") %>%
  group_by(No, Construction_Phase) %>%
  dplyr::summarize(
    Earliest_Construction_Start_Date = min(ymd(Construction_Start_Date), na.rm = TRUE),
    Latest_Commercial_Operation_Date = max(ymd(Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month)), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    Middle_Year = year(Earliest_Construction_Start_Date + 
                         (Latest_Commercial_Operation_Date - Earliest_Construction_Start_Date) / 2)
  )



merged_data <- merged_data %>%
  left_join(grouped_data %>% select(No, Construction_Phase, Middle_Year), 
            by = c("No", "Construction_Phase"))%>%
  left_join(grouped_data_construction %>% select(No, Construction_Phase, Middle_Year), 
            by = c("No", "Construction_Phase")) %>%
  mutate(Middle_Year = coalesce(Middle_Year.x, Middle_Year.y)) %>%
  select(-Middle_Year.x, -Middle_Year.y)

merged_data <- merged_data %>%
  mutate(Initial_unit_costs_yuan_per_kW = as.numeric(Initial_unit_costs_yuan_per_kW),
         Final_unit_costs_yuan_per_kW = as.numeric(Final_unit_costs_yuan_per_kW),
         Tech_generation = as.character(Tech_generation),
  )

merged_data$Middle_Year <- as.numeric(merged_data$Middle_Year)
price_index_df$Year <- as.numeric(price_index_df$Year)

merged_data <- merged_data %>%
  mutate(
    Commercial_Operation_Date = case_when(
      is.na(Commercial_Operation_Date) ~ Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month),
      TRUE ~ Commercial_Operation_Date
    )
  )%>%
  mutate(
    Final_unit_costs_yuan_per_kW = case_when(
      is.na(Final_unit_costs_yuan_per_kW) ~ Initial_unit_costs_yuan_per_kW,
      TRUE ~ Final_unit_costs_yuan_per_kW
    )
  )

merged_data <- merged_data %>%
  mutate(
    Construction_Start_Date = as.Date(Construction_Start_Date),
    Commercial_Operation_Date = as.Date(Commercial_Operation_Date)
  ) %>%
  left_join(price_index_df, by = c("Middle_Year" = "Year")) %>%
  rowwise() %>%
  mutate(
    #yearly_investment = list(calculate_investment_percentage(Construction_Start_Date, Commercial_Operation_Date)),
    Initial_unit_costs_yuan_per_kW_adjusted = Initial_unit_costs_yuan_per_kW / Cumulative_CPI,
    Final_unit_costs_yuan_per_kW_adjusted = Final_unit_costs_yuan_per_kW / Cumulative_CPI,
    Initial_total_investment_costs_kW_2020_yuan = Initial_unit_costs_yuan_per_kW / Cumulative_CPI,
    Final_total_investment_costs_kW_2020_yuan = Final_unit_costs_yuan_per_kW / Cumulative_CPI
  ) %>%
  ungroup()

merged_data <- merged_data %>%
  mutate(Unit_Name = paste0(gsub(" nuclear power plant", "", Project_Name), " ", Unit_Name))%>%
  mutate(Actual_Construction_Time_Month = as.numeric(difftime(Commercial_Operation_Date, Construction_Start_Date, units = "weeks")) / 4.34524) %>%
  mutate(Commercial_Operation_Year = year(Commercial_Operation_Date))

merged_data <- merged_data %>%
  mutate(
    Actual_Construction_Time_Month = as.numeric(difftime(Commercial_Operation_Date, Construction_Start_Date, units = "days")) / 30.44,#30.44 is the average number of days in a month
    Structural_construction_stage_days = as.numeric(difftime(Dome_lift_date, Construction_Start_Date, units = "days")),
    Equipment_installation_stage_days = as.numeric(difftime(Cold_test_date, Dome_lift_date, units = "days")) ,
    Testing_stage_days = as.numeric(difftime(Commercial_Operation_Date, Cold_test_date, units = "days")),
  )%>%
  mutate(
    Time_Overrun_Months = Actual_Construction_Time_Month - Initial_Planned_Construction_Time_Month
  ) %>%
  mutate(
    Time_Overrun_Percentage = (Actual_Construction_Time_Month - Initial_Planned_Construction_Time_Month) / Initial_Planned_Construction_Time_Month * 100
  ) %>%
  mutate(
    Cost_Overrun_kW_2020_yuan = Final_total_investment_costs_kW_2020_yuan - Initial_total_investment_costs_kW_2020_yuan,
    Cost_Overrun_Percentage = (Final_total_investment_costs_kW_2020_yuan - Initial_total_investment_costs_kW_2020_yuan) / Initial_total_investment_costs_kW_2020_yuan * 100,
    Commercial_Operation_Year = as.numeric(format(Commercial_Operation_Date, "%Y")),
    Equipment_domestic_content_rates_from_news = Domestic_Content_Rate ,           
    Equipment_domestic_content_rates_from_blue_book_2018 = Domestic_Content_Rate_other_reported_values
  )



grouped_data <- merged_data %>%
  group_by(No, Construction_Phase) %>%
  dplyr::summarize(
    Construction_Start_Date = min(Construction_Start_Date, na.rm = TRUE),  # Choose the earliest
    Commercial_Operation_Date = max(Commercial_Operation_Date, na.rm = TRUE)  # Choose the latest
  )%>%
  rowwise()%>%
  dplyr::mutate(
    yearly_investment = list(calculate_investment_percentage(Construction_Start_Date, Commercial_Operation_Date)),
    #occ_share = 1/purrr::map_dbl(yearly_investment, calculate_total_investment)
  )%>%
  ungroup()%>%
  dplyr::mutate(
    occ_share = 1/purrr::map_dbl(yearly_investment, calculate_total_investment)
  )
  
merged_data <- merged_data %>%
  left_join(grouped_data %>% select(No, Construction_Phase, occ_share), 
            by = c("No", "Construction_Phase"))%>%
  mutate(OCC_kW_2020_yuan = Final_unit_costs_yuan_per_kW_adjusted * occ_share,
         OCC_kW_2020_dollar = OCC_kW_2020_yuan/exchange_rate_dollar_cny)%>%
  mutate(
    Model = Model_series
     )



# Convert relevant columns to Date type 
merged_data <- merged_data %>%
  mutate(
    Construction_Start_Date = as.Date(Construction_Start_Date),
    Dome_lift_date = as.Date(Dome_lift_date),
    Cold_test_date = as.Date(Cold_test_date),
    Commercial_Operation_Date = as.Date(Commercial_Operation_Date)
  )


# Calculate the duration of each period
merged_data <- merged_data %>%
  mutate(
    Construction_period_days = as.numeric(Dome_lift_date - Construction_Start_Date),
    Installation_period_days = as.numeric(Cold_test_date - Dome_lift_date),
    Test_period_days = as.numeric(Commercial_Operation_Date - Cold_test_date),
    
    # Handle NAs by creating combined periods
    Construction_Installation_period = ifelse(is.na(Dome_lift_date),
                                              as.numeric(Cold_test_date - Construction_Start_Date), NA),
    Installation_Test_period = ifelse(is.na(Cold_test_date),
                                      as.numeric(Commercial_Operation_Date - Dome_lift_date), NA),
    All_Construction_period = as.numeric(Commercial_Operation_Date - Construction_Start_Date)
  ) %>%
  mutate(
    Expected_Commerce_Date = ifelse(
      Status == "construction",
      Construction_Start_Date %m+% months(Initial_Planned_Construction_Time_Month),
      NA
    )
  )%>%filter(
   Tech_generation!= "4"
  )

colnames(merged_data)


selected_columns <- c("No",
                      "Project_Name",
                      "Project_Name_CHN"  ,
                      "Unit_Name",
                      "Construction_Phase",
                      "Capacity_MW",
                      "Model",
                     
                      "Owner_group",
                      
                      "Nuclear_island_construction_company",
                      "Nuclear_island_installation_company",
                      "Status",
                      "Construction_Start_Date",
                      "Dome_lift_date",
                      "Cold_test_date",
                      "First_Criticality_Date" ,
                      "First_Grid_Connection",
                      "Commercial_Operation_Date",
                      
                     
                      'Structural_construction_stage_days' ,
                      'Equipment_installation_stage_days' ,
                      'Testing_stage_days',
                      
                      "Initial_Planned_Construction_Time_Month" ,
                      "Actual_Construction_Time_Month"  ,
                      "Time_Overrun_Months" ,
                      
                      "Initial_unit_costs_yuan_per_kW"   ,
                      "Final_unit_costs_yuan_per_kW" ,
                      "Initial_total_investment_costs_kW_2020_yuan"  ,
                      "Final_total_investment_costs_kW_2020_yuan"  ,
                      "Cost_Overrun_kW_2020_yuan" ,
                      
                      "OCC_kW_2020_yuan"  ,
                      "OCC_kW_2020_dollar" ,
                      
                      "Equipment_domestic_content_rates_from_news",
                      "Equipment_domestic_content_rates_from_blue_book_2018",
                      "GEM unit ID" 
                      
)

#Qinshan-3 did not follow three-stage construction
merged_datasets <- merged_data %>% select(all_of(selected_columns))

merged_datasets$Structural_construction_stage_days[merged_datasets$Model == "CANDU 6"] <- NA
merged_datasets$Equipment_installation_stage_days[merged_datasets$Model == "CANDU 6"] <- NA
merged_datasets$Testing_stage_days[merged_datasets$Model == "CANDU 6"] <- NA





#Other countries 
occ_data_other_countries <- occ_data_other_countries %>%
  filter(!(Note %in% c("Turnkey", "Demonstration","French GCR","US PWR")))

occ_data_other_countries$OCC <- as.numeric(occ_data_other_countries$OCC)
occ_data_other_countries$OCC_kW_2020_dollar <- dollar_2010_to_2020 * occ_data_other_countries$OCC 

# Step 2: Filter GEM_nuclear for relevant columns and countries
GEM_nuclear_filtered <- GEM_nuclear %>%
  select(`GEM unit ID`, Model, Country_Area, Capacity_MW, Status, Start_Year, `Construction Start Date`,`Commercial Operation Date`) %>%
  filter(Country_Area %in% c("France", "United States","South Korea"))

# Step 3: Perform a left join on `GEM unit ID`
US_FR_SK_data <- GEM_nuclear_filtered %>%
  left_join(occ_data_other_countries, by = c("GEM unit ID" = "GEM unit ID"))%>%
  filter(Status %in% c("operating","retired","construction")) %>%
  mutate(
    Commercial_Operation_Date=`Commercial Operation Date`,
    Construction_Start_Date=`Construction Start Date`,
    Capacity_MW = Capacity_MW
  )%>%
  select(`GEM unit ID`,Country_Area, Capacity_MW, Model,Status,Commercial_Operation_Date,OCC_kW_2020_dollar)


US_FR_SK_data$OCC_kW_2020_dollar[US_FR_SK_data$`GEM unit ID` == "G100000500116"] <- 6000
US_FR_SK_data$OCC_kW_2020_dollar[US_FR_SK_data$`GEM unit ID` == "G100000500125"] <- 15000    #https://www.ans.org/news/article-6463/iliftoffi-report-lifts-the-lid-on-cost-and-risk-in-push-to-nthofakind-reactors/#:~:text=The%20final%20cost%20for%20Vogtle,about%2050%20percent%20greater%20today.
US_FR_SK_data$OCC_kW_2020_dollar[US_FR_SK_data$`GEM unit ID` == "G100000500126"] <- 15000
US_FR_SK_data$OCC_kW_2020_dollar[US_FR_SK_data$`GEM unit ID` == "G100000500007"] <- 10000 #https://www.energybc.ca/cache/nuclear/nuclear2/www.world-nuclear.org/info/inf02.html#:~:text=It%20used%20levelised%20lifetime%20costs,but%20excluding%20interest%20during%20construction.)
US_FR_SK_data$Commercial_Operation_Date[US_FR_SK_data$`GEM unit ID` == "G100000500007"] <- "2024-12-21"


US_FR_SK_data <- US_FR_SK_data[is.na(US_FR_SK_data$OCC_kW_2020_dollar) == F,]

data_list <- list(
  "Merged_Datasets" = merged_datasets,
  "US_FR_SK_data" = US_FR_SK_data
)

# Write to an Excel file
write_xlsx(data_list, "../Supplementary_data.xlsx")
write_xlsx(data_list, "merged_data.xlsx")
