rm(list=ls(all=TRUE)); cat("\014") 
if(!require(pacman)) install.packages('pacman') 
pacman::p_load(ggplot2, dplyr,  ggrepel, readr, tidyr, readxl,xlsx,writexl)    

file_path <- "merged_data.xlsx"
merged_data <- read_excel(file_path, sheet = "Merged_Datasets") 
US_FR_SK_data <- read_excel(file_path, sheet = "US_FR_SK_data") 
merged_data$gem_id <- merged_data$`GEM unit ID` 
US_FR_SK_data$gem_id <- US_FR_SK_data$`GEM unit ID`
#Figure 1
merged_data$Country_Area <- "China"
merged_data$Commercial_Operation_Date <- as.Date(merged_data$Commercial_Operation_Date)
US_FR_SK_data$Commercial_Operation_Date <- as.Date(US_FR_SK_data$Commercial_Operation_Date)


China_data <- merged_data %>% select(gem_id,Country_Area,Capacity_MW,Model,Status,Commercial_Operation_Date,,OCC_kW_2020_dollar)
US_FR_SK_data <- US_FR_SK_data %>% select(gem_id,Country_Area,Capacity_MW,Model,Status,Commercial_Operation_Date,OCC_kW_2020_dollar)





all_occ_data <- rbind(China_data,US_FR_SK_data)
all_occ_data <- all_occ_data %>%mutate(Country_Area = factor(Country_Area, levels = c("United States", "France", "China","South Korea")))
all_occ_data$color_code <- paste0(all_occ_data$Country_Area ,all_occ_data$Status)

country_colors <- c(
  "Chinaoperating" = "#953721",
  "Chinaconstruction" = "#953721",
  "Franceretired" = "#05004A",
  "Franceoperating" = "#05004A",
  "United Statesoperating" = "#396CB0",
  "United Statesretired" = "#396CB0",
  "South Koreaoperating" = "#309143",
  "South Korearetired" = "#309143",
  "South Koreaconstruction" = "#309143"
  # Add more as needed
)

country_fill <- c(
  "Chinaoperating" = "#D2744C",
  "Chinaconstruction" = "white",
  "Franceretired" = "white",
  "Franceoperating" = "#333F7E",
  "United Statesoperating" = "#9FD7F5",
  "United Statesretired" = "white",
  "South Koreaoperating" = "#309143",
  "South Korearetired" = "white",
  "South Koreaconstruction" = "white"
  #"Russia" = "#6a3d9a"
  # Add more as needed
)


# Set axis limits
x_axis_limits <- as.Date(c("1970-01-01", "2030-12-31"))

# Prepare annotation positions
facet_titles <- all_occ_data %>%
  group_by(Country_Area) %>%
  summarize(
    label = unique(Country_Area),
    x = as.Date("1965-01-01"),
    y = max(OCC_kW_2020_dollar / 1000, na.rm = TRUE) * 1.0
  )


# Plot
ggplot(all_occ_data, aes(x = as.Date(Commercial_Operation_Date))) +
  # Historical accident markers
  geom_vline(xintercept = as.Date("1979-03-28"), color = "grey50", linetype = "dashed", linewidth = 0.3, alpha = 0.7) +  # TMI
  geom_vline(xintercept = as.Date("1986-04-26"), color = "grey50", linetype = "dashed", linewidth = 0.3, alpha = 0.7) +  # Chernobyl
  geom_vline(xintercept = as.Date("2011-03-11"), color = "grey50", linetype = "dashed", linewidth = 0.3, alpha = 0.7) +  # Fukushima
  
  # Scatter points
  geom_point(aes(y = OCC_kW_2020_dollar / 1000, fill = color_code, color = color_code,shape = Status),
             size = rel(2), alpha = 0.9) +
  
  # Trend lines (full data)
  geom_smooth(
    method = "lm",
    aes(y = OCC_kW_2020_dollar / 1000, color = Country_Area),
    se = FALSE,
    linetype = "solid",
    size = 0.5
  ) +
  
  # Labels and axis formatting
  labs(
    x = "Commercial Operation Time",
    y = "Overnight Construction Costs (US$ per Watt)*",
    shape = "Status"
  ) +
  scale_x_date(
    limits = x_axis_limits,
    breaks = as.Date(c("1970-01-01", "1980-01-01", "1990-01-01",
                       "2000-01-01", "2010-01-01", "2020-01-01", "2030-01-01")),
    labels = c("1970", "1980", "1990", "2000", "2010", "2020", "2030")
  ) +
  
  scale_shape_manual(
    values = c("construction" = 21, "operating" = 21, "retired" = 23),
    labels = c("construction" = "under construction", "operating" = "operating", "retired" = "retired")
  ) +
  scale_color_manual(values = country_colors)+
  scale_fill_manual(values = country_fill)+
  theme_minimal() +
  scale_size_continuous(range = c(1, 2)) +
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 0.5),
    strip.background = element_blank(),
    legend.title = element_text(size = rel(0.7)),
    legend.text = element_text(size = rel(0.6)),
    legend.position = "bottom",
    legend.key.size = unit(0.5, "lines"),
    legend.spacing.y = unit(0.1, "cm"),
    strip.text = element_blank(),
    axis.title.x = element_text(size = rel(0.8)),
    axis.title.y = element_text(size = rel(0.8)),
    axis.text.x = element_text(angle = 0),
    axis.ticks = element_line(color = "black", size = 0.5),
    panel.grid.major.x = element_line(color = "grey95", size = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )


ggsave(filename = "figures/all_country_cost_trends.pdf",width = 8, height = 6)



color_model <- c("AP/CAP" = "#1A9993", "CANDU 6" = "#FD8CC1", "CNP" = "#FFBB78",
                 "CPR/ACPR" = "#526E2D","EPR" = "#71D0F5", "HPR" = "#C80813",
                 "M310" = "#AD8BC9", "VVER" = "#A8786E",
                 "CP0" = "#6388B4","CP1" = "#FFAE34", "CP2" = "#EF6F6A",
                 "P4" = "#8CC2CA", "P'4" = "purple", "N4" = "#55AD89",
                 "B&W" = "#439EB7","CE" = "#E28B55","WH" = "#DCB64D","BWR" = "#835B82",
                 "NA/others" = "grey")

color_model_order <- c(
  "M310","VVER","CANDU","CNP","CPR/ACPR","EPR","HPR","AP/CAP", 
  "CP0" ,"CP1" ,"CP2","P4", "P'4","N4",
  "B&W","CE" ,"WH" ,"BWR" ,"NA/others"
)

merged_data$Final_total_investment_costs_kW_2020_yuan
text_rel = 1.3
ggplot(merged_data, aes(x = as.Date(Commercial_Operation_Date))) +
  geom_vline(xintercept = as.Date("2024-07-01"), linetype = "dashed", color = "grey", linewidth = 0.5) + #merged_data_operating_construction$Commercial_Operation_Date[55] + lubridate::days(37)
  geom_hline(yintercept =2000/1000*6.9232, linetype = "solid", color = "#95CC5E", linewidth = 0.5) + 
  annotate("text", x =as.Date("2000-07-01"), y = 13.1, label = paste("$2000/kW"), size = 5, color = "#95CC5E") +  
  geom_point(aes(y = Final_total_investment_costs_kW_2020_yuan/1000,size = Capacity_MW, shape = Status, color = as.character(Model)), alpha = 0.9) +
  scale_y_continuous(breaks = c(0,10,20,30,66),limits = c(0,67)) + 
  labs(x = "Commercial Operation Time",
       y = "Unit Capital Investment Costs (yuan/W, 2020 price)",
       size = "Capacity (MW)",
       color = "Model Series",
       shape = "Status, as of July 2024") +
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = rel(text_rel)),  
    axis.text = element_text(color = "black", size = rel(text_rel)),  
    axis.title = element_text(color = "black", size = rel(text_rel)), 
    axis.ticks = element_line(color = "black", size = rel(text_rel)),
    legend.title =  element_text(color = "black", size = rel(text_rel)), 
    legend.text =  element_text(color = "black", size = rel(text_rel)), 
    panel.grid = element_blank()  
  ) +
  scale_color_manual( values = color_model) +
  scale_shape_manual(
    values = c("construction" = 17, "operating" = 16),  # Customize shapes: 17 = triangle, 16 = circle
    labels = c("construction" = "Under construction", "operating" = "Operating")  
  )+
  scale_size_continuous(range = c(1,5))+
  ggbreak::scale_y_break(c(0.5, 10), expand = F) +  
  ggbreak::scale_y_break(c(30.1, 63), expand = F)   


ggsave(filename = "figures/china_investment_costs.pdf",width = 8*1.2, height = 5*1.2)



indigenization_figure_data <- merged_data %>%
  filter(Status == "operating") %>%
  group_by(No,Project_Name, Construction_Phase) %>%
  summarise(
    OCC_kW_2020_dollar = mean(OCC_kW_2020_dollar, na.rm = TRUE),
    Domestic_Content = mean(c(Equipment_domestic_content_rates_from_news, Equipment_domestic_content_rates_from_blue_book_2018), na.rm = TRUE),
    max_Domestic_Content = max(c(Equipment_domestic_content_rates_from_news, Equipment_domestic_content_rates_from_blue_book_2018), na.rm = TRUE),
    min_Domestic_Content = min(c(Equipment_domestic_content_rates_from_news, Equipment_domestic_content_rates_from_blue_book_2018), na.rm = TRUE),
    Capacity_MW = sum(Capacity_MW, na.rm = TRUE),
    Model = first(Model)
  )


lm_model <- lm(OCC_kW_2020_dollar ~ Domestic_Content, data = indigenization_figure_data)
summary(lm_model)



ggplot(indigenization_figure_data, aes(x = Domestic_Content, y = OCC_kW_2020_dollar/1000)) +
  geom_point(aes(color = as.character(Model)),size = rel(2),alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", size = 0.5, color = "black") +
  scale_x_continuous(labels = scales::percent_format(scale = 100), limits = c(0, 1)) + 
  scale_y_continuous(breaks = c(1,2,3,4,8.4), limits = c(1, 9)) +
  labs(
    y = "Overnight Construction Costs ($/W, 2020 price)",
    x = "Domestic Content Rate (%)",
    color = "Model",
    size = "Capacity (MW)"
  ) +
  theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = rel(1)),
    axis.text = element_text(color = "black", size = rel(1)),
    axis.title = element_text(color = "black", size = rel(1)),
    axis.ticks = element_line(color = "black", size = rel(1)),
    legend.text = element_text(color = "black", size = rel(1)),
    panel.grid = element_blank()  
  ) +
  scale_color_manual(values = color_model) +
  #ggbreak::scale_y_break(c(0, 1), expand = F) + 
  ggbreak::scale_y_break(c(4, 8), expand = F) +
  #guides(color = "none", size = guide_legend(title = "Capacity (MW)")) +
  theme(#legend.position = "inside",
    legend.position.inside = c(0.2, 0.5))

ggsave(filename = "figures/indigenization_costs.pdf",width = 5*1.2, height = 3*1.2)



learning_rate_analysis <- function(data, capacity_col, cost_col, domestic_content_col) {
  
  if (!all(c(capacity_col, cost_col, domestic_content_col) %in% colnames(data))) {
    stop("One or more specified columns do not exist in the dataset.")
  }
  
  data$Commercial_Operation_Date
  data <- data %>%
    arrange(Commercial_Operation_Date)%>%
    mutate(
      Cumulative_Capacity_MW = cumsum(.data[[capacity_col]])  
    )
  
  # One-factor learning rate model
  model1 <- lm(log(data[[cost_col]]) ~ log(Cumulative_Capacity_MW), data = data)
  summary1 <- summary(model1)
  alpha1 <- coef(model1)["log(Cumulative_Capacity_MW)"]
  learning_rate1 <- 1 - 2^(alpha1)
  r_squared1 <- summary1$r.squared
  p_value1 <- summary1$coefficients["log(Cumulative_Capacity_MW)", "Pr(>|t|)"]
  
  # Two-factor learning rate with control for Domestic_Content
  model2 <- lm(log(data[[cost_col]]) ~ log(Cumulative_Capacity_MW) + log(data[[domestic_content_col]]), data = data)
  summary2 <- summary(model2)
  alpha2 <- coef(model2)["log(Cumulative_Capacity_MW)"]
  learning_rate2 <- 1 - 2^(alpha2)
  r_squared2 <- summary2$r.squared
  p_value2 <- summary2$coefficients["log(Cumulative_Capacity_MW)", "Pr(>|t|)"]
  
  
  num_data <- nrow(data)  # Total number of data points
  unique_costs <- length(unique(data[[cost_col]]))  # Number of unique cost data
  
  
  results <- list(
    one_factor_model = list(
      Coefficients = coef(model1),
      P_Value = p_value1,
      Learning_Rate = learning_rate1,
      R_Squared = r_squared1,
      Num_Data = num_data,
      Unique_Costs = unique_costs
    ),
    two_factor_model = list(
      Coefficients = coef(model2),
      P_Value = p_value2,
      Learning_Rate = learning_rate2,
      R_Squared = r_squared2,
      Num_Data = num_data,
      Unique_Costs = unique_costs
    )
  )
  
  return(results)
}

tableS2_data <- merged_data %>%
  filter(Status == "operating") %>%
  mutate(
    Domestic_Content = rowMeans(
      cbind(Equipment_domestic_content_rates_from_news, Equipment_domestic_content_rates_from_blue_book_2018), 
      na.rm = TRUE
    )
  )


learning_rate_analysis(tableS2_data,"Capacity_MW", "OCC_kW_2020_dollar","Domestic_Content")
learning_rate_analysis(tableS2_data%>%filter(Unit_Name != "Daya Bay 1"&Unit_Name != "Daya Bay 2"&Unit_Name != "Qinshan 1-1"),"Capacity_MW", "OCC_kW_2020_dollar","Domestic_Content")
learning_rate_analysis(tableS2_data%>%filter(Model == "CNP"),"Capacity_MW", "OCC_kW_2020_dollar","Domestic_Content")
learning_rate_analysis(tableS2_data%>%filter(Model == "CPR/ACPR"),"Capacity_MW", "OCC_kW_2020_dollar","Domestic_Content")


