# creates a data frame with 12 rows and 3 columns
#with column names as Names, state and sales
df1=data.frame(Name=c('James','Paul','Richards','Marico','Samantha','Ravi','Raghu',
                      'Richards','George','Ema','Samantha','Catherine'),
               State=c('Alaska','California','Texas','North Carolina','California','Texas',
                       'Alaska','Texas','North Carolina','Alaska','California','Texas'),
               Sales=c(14,24,31,12,13,7,9,31,18,16,18,14))
head(df1)
# Selects the sales and state columns from df1 and groups sales by state 
# and apply the sum function on each State group
aggregate(df1$Sales, by=list(df1$State), FUN=sum)
#installing dplyr packages and loading it in our current R session
install.packages("dplyr")
library(dplyr)
# groups df1 by state and sums the sales by state 
# under new column called sum_sales
df1 %>% group_by(State) %>% summarise(sum_sales = sum(Sales))

wc <- read.csv("C:/Users/alexg/Downloads/Rscripts/WorldCupMatches.csv", header = TRUE, sep = ",")
#How many rows, how many columns?
nrow(wc)
ncol(wc)
#Use summary function to report the statistical summary of your data
summary(wc)
#Find how many unique locations matches were held at.
length(unique(wc$City))
#Find the average attendance.

#Find the average attendance.
# Convert Attendance column to numeric
#Find the average attendance.

#Find the average attendance.
# Convert Attendance column to numeric
wc$Attendance <- as.numeric( wc$Attendance)

# Remove any NA values that may result from conversion
wc3 <- wc[!is.na(wc$Attendance), ]

avg_attendance <- mean(wc3$Attendance)
print(paste("Average attendance:", avg_attendance))

#For each Home Team, total number of goals scored
# Remove NA values if any
wc2 <- wc[!is.na(wc$Home.Team.Goals), ]

# Aggregate total goals per Home Team
total_goals <- aggregate(Home.Team.Goals ~ Home.Team.Name,
                         data = wc2,
                         FUN = sum)

# Display first few rows
head(total_goals)
#Average number of attendees per year
# Remove NA rows (if any)
wc2 <- wc[!is.na(wc$Attendance), ]

# Aggregate average attendance per year
avg_attendance_year <- aggregate(Attendance ~ Year,
                                 data = wc2,
                                 FUN = mean)

# Show results
head(avg_attendance_year, 6)

#Is there a trend or pattern in the data in that sense?
plot(avg_attendance_year$Year,
     avg_attendance_year$Attendance,
     type = "b",
     xlab = "Year",
     ylab = "Average Attendance",
     main = "Average Attendance per World Cup Year")

#Use R to read the metabolites.csv 
met <- read.csv("C:/Users/alexg/Downloads/Rscripts/metabolite.csv",
                header = TRUE,
                stringsAsFactors = FALSE)

#Count the number of Alzheimer patients
num_alzheimer <- sum(met$Label == "Alzheimer")
num_alzheimer
#Count missing values for each column
# Count NA values per column
missing_counts <- colSums(is.na(met))
missing_counts
#Remove rows with missing Dopamine values
# Create a new data frame without rows where Dopamine is NA
met_no_dopamine_na <- met[!is.na(met$Dopamine), ]
head(met_no_dopamine_na)
#Replace missing values in c4.OH.Pro with median
# Compute median (ignoring NA)
median_c4 <- median(met_no_dopamine_na$`c4.OH.Pro`, na.rm = TRUE)
head(median_c4)
# Replace NA with median
met_no_dopamine_na$`c4.OH.Pro`[is.na(met_no_dopamine_na$`c4.OH.Pro`)] <- median_c4
head(met_no_dopamine_na$`c4.OH.Pro`)
#Optional: Drop columns with >25% missing values
# Calculate the proportion of missing values per column
missing_prop <- colSums(is.na(met_no_dopamine_na)) / nrow(met_no_dopamine_na)
head(missing_prop)
# Keep only columns with <= 25% missing values
met_clean <- met_no_dopamine_na[, missing_prop <= 0.25]
head(met_no_dopamine_na)
