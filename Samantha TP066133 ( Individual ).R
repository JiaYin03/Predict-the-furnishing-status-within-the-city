kl_property_data=read.csv("C:\\Users\\saman\\OneDrive - Asia Pacific University\\Degree Year 2 Sem 1\\PFDA\\Assignment\\5. kl_property_data.csv",header=TRUE)
View(kl_property_data)

#install packages("tidyverse")
library(tidyverse)
View(kl_property_data)

#make a new sub set of data frame that Location == Mont Kiara
MK_dataset <- kl_property_data[grepl("Mont Kiara", kl_property_data$Location, ignore.case = TRUE), ]
View(MK_dataset)

#replace all empty data to NA
MK_dataset[MK_dataset == ""] <- NA #replace all empty string with NA
View(MK_dataset)

#view datatype of each column
glimpse(MK_dataset)

#replace NA with reasonable data
MK_dataset <- MK_dataset %>% 
  mutate(Furnishing = replace_na(Furnishing,"Unknown")) 

MK_dataset <- MK_dataset %>% 
  mutate(Car.Parks = replace_na(Car.Parks,0)) 

MK_dataset <- MK_dataset %>% 
  mutate(Bathrooms = replace_na(Bathrooms,1)) 

unique(MK_dataset$Furnishing)

#check if there is any NA data left
MK_dataset %>% 
  filter(!complete.cases(.)) %>% 
  View()

#remove rows if the Rooms and Size are NA
MK_dataset <- MK_dataset[!is.na(MK_dataset$Rooms)& !is.na(MK_dataset$Size),]

#Remove RM and coma from the Price column
MK_dataset$Price <- gsub(",", "", gsub("RM", "", MK_dataset$Price))

#Split column into Type and Size, and remove unnecessary data
MK_dataset <- separate(MK_dataset, col = Size, into = c("Type", "Type.Size"), sep = " : ")

MK_dataset <- MK_dataset[grepl("sq\\. ft\\.", MK_dataset$Type.Size, ignore.case = TRUE), ]

MK_dataset <- MK_dataset %>% 
  rename("Price(RM)" = Price, "Type.Size(sq.ft.)" = Type.Size)

MK_dataset$`Type.Size(sq.ft.)`<- gsub("sq\\. ft\\.", "", gsub(",", "", MK_dataset$`Type.Size(sq.ft.)` ))

##### Explanation for document ######

#Remove +1& +2 and +in the Rooms column
MK_dataset$Rooms <- gsub("\\+1", "", MK_dataset$Rooms)
MK_dataset$Rooms <- gsub("\\+2", "", MK_dataset$Rooms)
MK_dataset$Rooms <- gsub("\\+", "", MK_dataset$Rooms)

#Replace studio to 1
MK_dataset$Rooms <- gsub("Studio", "1", MK_dataset$Rooms)

#Remove the word in the bracket in Property.Type column
MK_dataset$Property.Type <- gsub("\\([^)]+\\)", "", MK_dataset$Property.Type)


#filter out the column "Type.Size" that contain character other than digit
MK_dataset <- MK_dataset %>%
  filter(grepl("[[:digit:]]", `Type.Size(sq.ft.)`))

MK_dataset <- MK_dataset %>%
  filter(!grepl("[[:alpha:]]", `Type.Size(sq.ft.)`))

#replace NA to 0 in column Price
MK_dataset <- MK_dataset %>%
  mutate(`Price(RM)` = if_else(is.na(`Price(RM)`), '0', `Price(RM)`))

MK_dataset %>% 
  filter(!complete.cases(.)) %>% 
  View()

#Delete duplicate data
MK_dataset <- unique(MK_dataset)

#check the datatype of each column
glimpse(MK_dataset)

#Change the datatypes
MK_dataset$`Price(RM)`=as.numeric(MK_dataset$`Price(RM)`)
MK_dataset$Rooms=as.numeric(MK_dataset$Rooms)
MK_dataset$`Type.Size(sq.ft.)`=as.numeric(MK_dataset$`Type.Size(sq.ft.)`)

glimpse(MK_dataset)

#check if the overall data are reasonable
summary(MK_dataset)

#Data Validation
MK_dataset <- MK_dataset %>%
  mutate(`Price(RM)`= if_else(`Price(RM)` == 0, mean(`Price(RM)`, na.rm = TRUE), `Price(RM)`))

MK_dataset <- MK_dataset %>%
  mutate(`Type.Size(sq.ft.)`= if_else(`Type.Size(sq.ft.)` == 0, 
                    mean(`Type.Size(sq.ft.)`, na.rm = TRUE), round(`Type.Size(sq.ft.)`,0)))

#double check the overall data
summary(MK_dataset)

#====================================================================================================================

  #INDIVIDUAL PART

#Objective 1: The impact of furnishing status on price in Mont Kiara

### Analysis 1 : Check Furnishing status in KL Property Data

# Count for Unfurnished
Unfurnished <- table(kl_property_data$Furnishing)["Unfurnished"]

# Count for Partly Furnished
Partly_furnished <- table(kl_property_data$Furnishing)["Partly Furnished"]

# Count for Fully Furnished
Fully_Furnished <- table(kl_property_data$Furnishing)["Fully Furnished"]

print(Unfurnished)
print(Partly_furnished)
print(Fully_Furnished)

#### Visualization for analysis 1

library(ggplot2)
library(ggpattern)

Kl_data <- data.frame(
  Furnishing = c("Unfurnished", "Partly Furnished", "Fully Furnished"),
  Count = c(unfurnished, Partly_furnished, Fully_Furnished)  
)

# Calculate percentage
Kl_data$Percentage <- (Kl_data$Count / sum(Kl_data$Count))

# Create a bar chart with ggpattern and additional features
ggplot(Kl_data, aes(x = Furnishing, y = Count)) +
  geom_col_pattern(
    aes(pattern = Furnishing,
        pattern_angle = Furnishing,
        pattern_spacing = 0.2,
        fill = Furnishing),
    fill = 'white',
    colour = 'black',
    pattern_density = 0.5,
    pattern_fill = '#FCCC99',
    pattern_colour = 'darkgrey'
  ) +
  scale_pattern_fill_manual(values = c("white", "black", "pink")) +  # Specify pattern fill colors
  theme_minimal() +
  geom_text(
    aes(label = paste0(Count, " (", scales::percent(Percentage), ")")),
    position = position_stack(vjust = 1),
    size = 4,
    color = "black"
  ) +
  labs(title = "Furnishing Status in KL Property", x = "Furnishing", y = "Count") +
  theme(plot.title = element_text(hjust = 0.6, family = "mono", face = "bold", size = 15))  # Center the title

#==========================================================================================================================
  
### Analysis 2 : Check Furnishing Status in Mont Kiara

# Define a function to count and print the results
count_and_print <- function(data, category) {
  count_result <- nrow(data[data$Furnishing == category, ])
  cat(category, ": ", count_result, "\n")
  return(count_result)
}

# Create a data frame for the results
results <- data.frame(
  Category = c("Unfurnished", "Partly Furnished", "Fully Furnished"),
  Count = sapply(c("Unfurnished", "Partly Furnished", "Fully Furnished"), 
                 function(cat) count_and_print(MK_dataset, cat))
)

# Print the results
print(results)

###Visualization for analysis 2

results$Percentage <- (results$Count / sum(results$Count)) * 100

# Create a horizontal bar plot with ggplot2
ggplot(results, aes(x = Count, y = Category, fill = Category)) +
  geom_bar(stat = "identity", width = 0.7, color = "white") +
  geom_col(width = 0.7, fill = "transparent", color = "black", position = position_dodge(width = 0.7)) +
  scale_fill_manual(values = c("#FFCCFF", "#FF99FF", "#FF66FF")) +
  labs(title = "Furnishing Status in Mont Kiara", x = "Property Count", y = "Furnishing") +
  theme_minimal() +
  theme(
    axis.title.y = element_blank(),  # Hide y-axis label
    axis.text.y = element_blank(),   # Hide y-axis tick labels
    panel.grid.major.x = element_blank(),  # Hide x-axis grid lines
    panel.grid.minor.x = element_blank(),  # Hide x-axis minor grid lines
    plot.title = element_text(hjust = 0.6, family = "mono", face = "bold", size = 15),
    text = element_text(color = "black")  # Set text color to black
  ) +
  geom_text(
    aes(label = paste0(Count, " (", sprintf("%.1f%%", Percentage), ")")),
    hjust = 1.05,
    vjust = -1.25,
    size = 4,
    color = "black"
  ) +
  geom_segment(
    aes(x = 0, xend = Count, y = Category, yend = Category),
    color = "black"
  )


#===========================================================================================================================

### Analysis 3 : Check if the Price is > 600,000 in Mont Kiara

# Function to count and print results
count_and_print <- function(data, furnishing_category, price_threshold) {
  count_result <- nrow(data[data$`Price(RM)` > price_threshold & data$Furnishing == furnishing_category, ])
  cat(furnishing_category, " > ", "RM 600,000", ": ", count_result, "\n")
  return(count_result)
}

# Define price threshold
price_threshold <- 600000

results <- data.frame(
  Category = c("Unfurnished", "Partly Furnished", "Fully Furnished"),
  Count = sapply(c("Unfurnished", "Partly Furnished", "Fully Furnished"), 
                 function(cat) count_and_print(MK_dataset, cat, price_threshold))
)

# Convert Count to numeric explicitly
results$Count <- as.numeric(results$Count)

# Calculate total properties
total_properties <- sum(results$Count)

###Visualization for analysis 3

# Create a donut chart

library(ggplot2)

# Calculate percentages
results$Percentage <- (results$Count / total_properties) * 100

ggplot(results, aes(x = "", y = Count, fill = Category)) +
  geom_bar(stat = "identity", color = "white", width = 0.5) +
  coord_polar("y") +
  theme_minimal() +
  geom_text(aes(label = paste(Count, " (", sprintf("%.1f%%", Percentage), ")")), position = position_stack(vjust = 0.5),
            colour = "black") + annotate("text", x = 0, y = 0, label = paste("Total\n", total_properties, "Properties"), 
                                         size = 4, color = "purple",family = "mono") +
  labs(title = "Price based on the Furnishing Status",
       fill = "Furnishing Category",
       y = "Property Count",
       x = "") +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.6, family = "mono", face = "bold", size = 15)
  )

#=========================================================================================================================

### Analysis 4 : Check if the room in Partly_Furnished is more than 2 rooms in Mont Kiara

# Function to filter and count data
filter_and_count <- function(data, condition_function) {
  filtered_data <- condition_function(data)
  count_result <- nrow(filtered_data)
  return(count_result)
}

# Function to define conditions for less than or equal to 2 rooms
condition_less_than_2 <- function(data) {
  return(data[data$Rooms <= 2 & data$Furnishing == "Partly Furnished" & data$`Price(RM)` > 600000, ])
}

# Function to define conditions for more than 2 rooms
condition_more_than_2 <- function(data) {
  return(data[data$Rooms > 2 & data$Furnishing == "Partly Furnished" & data$`Price(RM)` > 600000, ])
}

# Define price threshold
price_threshold <- 600000

# Count and print results using functions
Partly_Furnished_less_than_2 <- filter_and_count(MK_dataset, condition_less_than_2)
Partly_Furnished_more_than_2 <- filter_and_count(MK_dataset, condition_more_than_2)

# Create a data frame for the results
results <- data.frame(
  Category = c("Partly Furnished (<= 2 rooms)", "Partly Furnished (> 2 rooms)"),
  Count = c(Partly_Furnished_less_than_2, Partly_Furnished_more_than_2)
)

# Print the results
print(results)

#Visualization for analysis 4
library(ggplot2)

# Calculate total properties
total_properties <- sum(results$Count)

# Calculate percentages
results$Percentage <- (results$Count / total_properties) * 100

# Create a vector of colors for each lollipop
lollipop_colors <- c("#CC00FF", "#66CCCC")

# Plot the lollipop graph with different colors
ggplot(results, aes(x = Category, y = Count)) +
  geom_segment(aes(xend = Category, yend = 0, color = Category), size = 1) +
  geom_point(aes(color = Category), size = 3) +
  geom_text(aes(label = paste(Count, " (", sprintf("%.1f%%", Percentage), ")")), vjust = -1, hjust = 0.5, 
            color = "black", size = 4) +
  scale_color_manual(values = lollipop_colors) +  # Set manual color scale
  labs(x = "Furnishing Category", y = "Property Count") +
  ggtitle("The rooms status for partly furnished in Mont Kiara") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, family = "mono", face = "bold", size = 15)
  )

#===============================================================================================================================================================

### Analysis 5 : Check the sqft for Partly Furnished - more than 2 rooms

# Define conditions for properties less than or equal to 1800 sqft and more than 1800 sqft
condition_less_than_1800 <- MK_dataset$Rooms > 2 &
  MK_dataset$Furnishing == "Partly Furnished" &
  MK_dataset$`Type.Size(sq.ft.)` <= 1800.000 &
  MK_dataset$`Price(RM)` > 600000

condition_more_than_1800 <- MK_dataset$Rooms > 2 &
  MK_dataset$Furnishing == "Partly Furnished" &
  MK_dataset$`Type.Size(sq.ft.)` > 1800.000 &
  MK_dataset$`Price(RM)` > 600000

# Count the number of instances satisfying each condition
count_less_than_1800 <- sum(condition_less_than_1800)
count_more_than_1800 <- sum(condition_more_than_1800)

# Display the results
cat("Number of Partly Furnished properties with more than 2 rooms, <= 1800 sqft, and price > 600000:", count_less_than_1800, "\n")
cat("Number of Partly Furnished properties with more than 2 rooms, > 1800 sqft, and price > 600000:", count_more_than_1800, "\n")

#Visualization for analysis 5
library(ggplot2)

# Calculate percentages
percentage_less_than_1800 <- count_less_than_1800 / (count_less_than_1800 + count_more_than_1800) * 100
percentage_more_than_1800 <- count_more_than_1800 / (count_less_than_1800 + count_more_than_1800) * 100

# Create a data frame for the results
results <- data.frame(
  Category = c("<= 1800 sqft", "> 1800 sqft"),
  Count = c(count_less_than_1800, count_more_than_1800),
  Percentage = c(percentage_less_than_1800, percentage_more_than_1800)
)

# Combine Count and Percentage into a single label
results$Label <- paste0(results$Count, " (", sprintf("%.1f%%", results$Percentage), ")")

# Plot a line graph
ggplot(results, aes(x = Category, y = Count, group = 1)) +
  geom_line(color = "#CC33CC", size = 1) +
  geom_point(color = "#CC3399", size = 3) +
  geom_text(aes(label = Label), vjust = -0.5, color = "black", size = 4) +  
  labs(title = "Number of Partly Furnished Properties in Mont Kiara",
       x = "Property Size",
       y = "Property Count") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, family = "mono", face = "bold", size = 15))
#=====================================================================================================================================

# Conclusion
highest_property_count <- count_more_than_1800 
highest_property_count

total_properties_MK <- nrow(MK_dataset)
total_properties_MK

# Calculate the final percentage rounded to two decimal places
final_percentage <- round(highest_property_count / total_properties_MK * 100,2)

# Print the final percentage
final_percentage

#=====================================================================================================
#Anova test

MK_dataset$Furnishing <- as.factor(MK_dataset$Furnishing)
anova_result <- aov(`Price(RM)` ~ Furnishing,data = MK_dataset)
summary(anova_result)

























