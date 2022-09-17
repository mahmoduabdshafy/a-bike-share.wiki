Ask, Prepare, Process, Analyze, Share, Act.
Ask
The questions that need to be answered are:
1.How do annual members and casual riders use Cyclistic bikes differently?
2.Why would casual riders buy Cyclistic annual memberships?
3.How can Cyclistic use digital media to influence casual riders to become members?
Prepare
The dataset follows the ROCCC Analysis as described below:
Reliable - yes, not biased
Original - yes, can locate the original public data
Comprehensive - yes, not missing important information
Current - yes, updated monthly
Cited - yes
I will be using the public dataset located (https://divvy-tripdata.s3.amazonaws.com/index.html). The data has been made available by Motivate International Inc. under this (https://ride.divvybikes.com/data-license-agreement). 
Key Tasks Followed:
1.Downloaded data and copies have been stored on the computer.
2.I have downloaded the data for Aug 22 Period.
3.The data is in CSV (comma-separated values) format, and there are a total of 13 columns.
Installing and loading necessary packages
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("dplyr")

library(tidyverse)
library(ggplot2)
library(dplyr)
Importing data to Rstudio
Aug22 <- read.csv("202201-divvy-tripdata.csv")
Merging data into a data frame
triprawdata <- rbind(Jan,Feb,Mar,Apr,May,Jun,Jul,Aug,Sep,Oct,Nov,Dec,Jan22,Feb22)
Process
Cleaning and Preparing Data
nrow(triprawdata) #number of rows
ncol(triprawdata) #number of columns
head(triprawdata) #see the first 6 rows of the data frame
tail(triprawdata) #see the last 6 rows of the data frame
str(triprawdata)  #see list of columns and data types
summary(triprawdata) #statistical summary of data
colnames(triprawdata) #list of column names

 
# Column names
 [1] "ride_id"            "rideable_type"    
 [3] "start_station_name" "start_station_id"  
 [5] "end_station_name"   "end_station_id"    
 [7] "start_lat"          "start_lng"         
 [9] "end_lat"            "end_lng"           
[11] "member_casual"      "started_at"        
[13] "ended_at"           
 
Data consists of Disitnct Ride id, 3 different types of bikes, station names/ID/Longititude/latitude, member/casual rider and Ride starting/ending time.
Checking and Removing NA's
sum(is.na(triprawdata))
triprawdata<- na.omit(triprawdata)
Making data consistent
The date format is inconsistent, some data are in the YYYY-MM-DD format or MM/DD/YYYY. Check the attached code for details. All dates are converted into YYYY-MM-DD format.
Adding a column for Ride length
ride_length<- difftime(end_time[,], start_time[,], units = "mins")
ride_length<-data.frame(ride_length)
triprawdata <- cbind(triprawdata,ride_length)
Checking consistency of Ride length & Ride ID
Some ride length duration are negative, i.e start time is actually greater than the end time.
clean_data<-triprawdata%>% filter(ride_length>0) #filtering out the negative ride sum(duplicated(clean_data$ride_id))              # Checking duplicate ride ID
Adding columns for the day of the week into the data frame
weekday<- weekdays(clean_data$started_at
weekday<-  factor(weekday, levels =c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday","Sunday")) 
weekday<- data.frame(weekday)
clean_data<- cbind(clean_data,weekday))
Replacing missing station names in start station and end station names
#Filtering out starting stations with blank names

start_no_data<- clean_data%>% filter (start_station_name =="")%>% group_by(start_lat,start_lng,start_station_name,member_casual)%>% summarise(n=n())

exporting to excel and filtering out the top 50 used cordinates to identify station names and entering manually and imported back to Rstudio with same vector name.

#Filtering out starting stations with names

start_data<- clean_data%>% filter (start_station_name !="") %>%group_by(start_lat,start_lng,start_station_name,member_casual)%>% summarise(n=n())

# Merging both to make a data for starting stations with names

start_data <- data.frame(start_data)
start_data<- rbind(start_data,start_no_data)
#Filtering out ending stations with blank nam

end_no_data <- clean_data%>% filter(end_station_name=="")%>% group_by(end_lat,end_lng,end_station_name,member_casual)%>% summarise(n=n())
end_no_data<- na.omit(end_no_data)

exporting to excel and filtering out the top 25 used cordinates to identify station names and entering manually and imported back to Rstudio with same vector name.


#Filtering out ending stations with names

end_data_unclean <- clean_data%>% filter(end_station_name!="")%>% group_by(end_lat,end_lng,end_station_name,member_casual)%>% summarise(n=n())


# Merging both to make a data for ending stations with names

end_data<- rbind(end_data_unclean,end_no_data)
check the attached code for details.
Analyze
Key tasks
1.Aggregate your data so it’s useful and accessible.
2.Organize and format your data.
3.Perform calculations.
4.Identify trends and relationships.
Ride Analysis
cat('average duration of rides is : ', mean(clean_data$ride_length), "mins"
cat('maximum duration of rides is : ', round(max(clean_data$ride_length)/60/24), "days"))
clean_data%>% group_by(member_casual)%>% summarise(n=n())%>%
  mutate(percent = n*100/sum(n))
ggplot(data = clean_data,mapping= aes(x= member_casual)) +geom_bar() + labs(title="Member Vs Casual")
