#using Openair to assess air pollution in Edinburgh

#First, install and load the required packages

install.packages("openair")
install.packages("tidyverse")
install.packages("leaflet")

library(openair)
library(tidyverse)
library(leaflet)
library(openairmaps)


#Downloading Data

#Looking at all the Scottish Air Quality Network data
alldat <- importMeta(source = "saqn", all = TRUE)

#View the data in a table
View(alldat)


# Mapping the Locations of Monitoring Stations in Scotland

scot_unique <- distinct(alldat, site, .keep_all = TRUE) # Create a new object for the map

# Information for map markers to view Interactively
content <- paste(
  paste(
    scot_unique$site,
    paste("Code:", scot_unique$code),
    paste("Start:", scot_unique$start_date),
    paste("End:", scot_unique$end_date),
    paste("Site Type:", scot_unique$site_type),
    sep = "<br/>"
  )
)


# Plot map and display in the Viewer
leaflet(scot_unique) %>%
  addTiles() %>%
  addMarkers(~ longitude, ~ latitude, popup = content,
             clusterOptions = markerClusterOptions())

#Import data directly from Scottish Air Quality Network

#in this case, data from the St Leonards, coded 'ED3'
Scotdata<-importSAQN(  # This line says 'create a new dataset called Scotdata which is imported from the SAQN
  site = c("FW"),       # Gives the site code, in this case St Leonards in Edinburgh City center
  year = 2010:2025,    # Specifies the ranges in dates that you want data for
  pollutant = "all",   # Specifies the pollutants, 'all' means download all of them
  meta = FALSE,        # Suggests if you want to include additional information (set to false)
  ratified = FALSE,    # specifies if the data need to be quality assured (~6month lag time in data)
  to_narrow = FALSE    # Specifies if the data are to be stacked in a narrow column with separate labels
)

#View the data directly 
View(Scotdata)

############################################################
#Data Analysis

# Simple histogram to explore the data
hist(Scotdata$nox) # Change the $column to choose the variable of interest, in this case nox, or nitrous oxides

# Holistic summary data
summaryPlot(Scotdata)

#Plots a line plot of the concentrations, with the option to change many components
timePlot(selectByDate(Scotdata, year =2019:2020),  # Create a plot using the Scotdata for the years 2019-2021
         pollutant = c("no2"), # Data to be displayed is the NOx concentration
         group = FALSE,        # This splits the different pollutants into separate panels
         y.relation = "same",  # Y-axis on the plots will be standardised, allowing for direct comparison
         avg.time = "day",     # The data shown will be the daily average concentration. This can be changed to week, hour, month etc.
         statistic = "mean",   # The measurement approach of the data (e.g. mean, median upper 95% etc)
         stack = FALSE,         # This stacks different years on top of each other
         smooth = FALSE)       # This adds in a smooth trend line with a 95% confidence interval banding if set to TRUE

#Creates a general trendplot over time, 
smoothTrend(selectByDate(Scotdata, year =2019:2024),
            pollutant = c("nox"),
            deaseason = TRUE, # This attempts to correct for seasonal changes in the data - can be important for ozone formation
            ylab = "Concentration (ppb)", # This specifies the Y-axis title
            main = "Monthly Mean nox",  # This specifies the title
            date.breaks = 12  # This specifies how many date breaks you want in the X-axis
)

#Creates a temporal plot of NOx concentrations, 
timeVariation(Scotdata, pollutant = "nox")


# Here I have created a temporal plot for NOx concentrations before, during and after the first lockdown

#This line splits up the data by a specified date
Scotdata2 <- splitByDate(Scotdata, dates= c("23/3/2020","28/5/2020"), # specify the dates you want to consider between
                      labels = c("Before Lockdown","During Lockdown", "After Lockdown")) # Labels for the dates

# This is the code to generate the plot
timeVariation(Scotdata2, pollutant = "nox", 
              group = "split.by", #Tell R you want to split the dates into groups
              difference = FALSE) #Tell R that you don't want to calculate the differences in concentrations between two groups


#Generates a calendar plot for the years 2019 - 2021 for Nox
calendarPlot(Scotdata, pollutant = "nox", year = 2019:2021)


# Polar Plots: Computer Intensive Maps of concentration, wind speed and direction
polarPlot(Scotdata, pollutant = "nox",   #Generates a polarplot for nox concentrations
          type = c( "season", "year"), #splits the chart by year and by season
          statistic = "mean") # Returns the mean concentration


# Polar Plots: Comparing Two Time Periods
polarDiff(before = selectByDate(Scotdata, year = 2019), 
          after = selectByDate(Scotdata, year = 2020), 
          pollutant = "nox")



# Creates a simple scatter plot that can be used to explore relationships.
scatterPlot(Scotdata,
            x = "co", #This is the variable to go on the x-axis
            y = "nox") #This is the variable to go on the y-axis


scatterPlot(Scotdata,
            x = "co",
            y = "nox",
            linear = TRUE) #This line simply adds in the linear regression line and equation




##########################################################
#Additional/Further scripts for reference

#Add in several sites at once

df<-importSAQN(  # This line says 'create a new dataset called df which is imported from the SAQN
  site = c("ED3", "ED5", "ED1"),  # Here I have added in the codes for Gorgie and St John's Road to the dataset
  year = 2019:2020,    # Specifies the ranges in dates that you want data for
  pollutant = "all",   # Specifies the pollutants, 'all' means download all of them
  meta = FALSE,        # Suggests if you want to include additional information (set to false)
  ratified = FALSE,    # specifies if the data need to be quality assured (~6month lag time in data)
  to_narrow = FALSE    # Specifies if the data are to be stacked in a narrow column with separate labels
)

# Here we can display the three sites on the timeplot.
timePlot(selectByDate(df, year =2019:2020),  # Create a plot using df for the years 2019-2020
         pollutant = c("nox"), # Data to be displayed is the NOx concentration
         type = c("site"),     # This command will split the timeplot by site for nox
         group = FALSE,        # This splits the different pollutants into separate panels
         y.relation = "same",  # Y-axis on the plots will be standardised, allowing for direct comparison
         avg.time = "day",     # The data shown will be the daily average concentration. This can be changed to week, hour, month etc.
         statistic = "mean",   # The measurement approach of the data (e.g. mean, median upper 95% etc)
         stack = FALSE)         # This stacks different years on top of each other

#######################################################################