#load package and library
library(modelsummary)
library(haven)
library(lubridate)
library(dplyr)
library(fixest)
library(car)
# Load Data
ozone <- read_dta("Downloads/data-task-2025-ozone.dta") #ozone
pm<-read_dta("/Users/andyshen/Downloads/data-task-2025-pm.dta") #pm

# rename the column in pm
pm$county_code<-as.double(pm$county_code)
ozone$date<-as.Date(format(mdy(ozone$date), "%Y-%m-%d"))

#Section 1

#1. join the dataset
ca_air<-ozone|>left_join(pm, by = c("siteid", "date",'county_code'))
ca_air<-rename(ca_air,'AQI'='aqi','Ozone'='ozone_value','pm25'='pm25_value') #rename the column

# remove the label
for (nm in names(ca_air)) {
  attr(ca_air[[nm]], "label") <- NULL
}

#2. Summary Statistics
datasummary((Ozone+pm25+AQI)~(Mean+Median + Min + Max + SD), 
            data = ca_air,output="data.frame")


#3. Summary Statistics for Ozone
Ozone_Summary<-datasummary(factor(pm25_source)*(Ozone)~(Mean+Median + Min + Max + SD+N), 
            data = ca_air,output="data.frame")
rename(Ozone_Summary,"PM25_Source"='factor(pm25_source)')


#4. 
# first,the sample size is evidently smaller than the sample size in AQS. 
# Also, we observe that the maximum contained in the AirNow is almost a half of the maximum in AQS. It exists a large deviation, which means it's sampling and estimating process can be deviated from the AQS, whose procedure has been verified and recognized by the government.
# The Airnow's median and mean is one standard deviation below the mean of AQS score, which means the dataset exists the problem of under-estimation. 
# Combining with the sampling problem above, the Airnow may restrict their attention to the region with low PM25 pollution, instead of sampling from large population

#5. New dataset

#var: ozone pm25 aqi mortality county_name, county_code, date, csba name & code

ca_daycounty<-ca_air|>
  select(county_code,county_name,date,cbsacode,cbsaname,AQI,Ozone,mortality,pm25)|>
  group_by(county_name,date,county_code,cbsaname,cbsacode)|>
  summarise(
    Ozone = mean(Ozone, na.rm = TRUE),
    PM25 = mean(pm25, na.rm = TRUE),
    AQI = mean(AQI, na.rm = TRUE),
    Mortality = first(mortality),
    .groups = "drop"
  )

  
#6. How may counties are missing date

ca_daycounty|>
  group_by(county_name)|>
  count()|>
  filter(n<366)|>
  pull(county_name)

# There are 31 counties missing dates


#Section 2

#1. Distribution of Ozone and PM2.5

scaled_ozone<-scale(ca_daycounty$Ozone)
scaled_pm25<-scale(ca_daycounty$PM25)

plot(density(scaled_ozone),main="Distribution of Ozone and PM2.5",xlab="Value",ylab="Density",col="blue",xlim=c(-6,6),ylim=c(0,0.6))
lines(density(scaled_pm25), col = "red")
legend("topright", legend = c("Ozone", "PM2.5"), col = c("blue", "red"), lwd = 2)


#2. Feburary Plot
LA_Feb<-ca_daycounty|>
  filter(county_code==37 & date>= '2024-02-01' & date <= '2024-02-29')

plot(LA_Feb$date,LA_Feb$Ozone,,type='l',col='blue',xlab='Date',ylab="Ozone",xaxt='n',main="Time Series Data for Ozone")
lines(LA_Feb$Ozone,col='red')
axis.Date(1, at=seq(min(LA_Feb$date), max(LA_Feb$date), by="day"), format="%d")

# Yes, there exists a seria-correlation; as if we observe a sharp fall or increase in Ozone level on one day, we could usually see the sharp fall or increase continues in the following one to two days.
# I would like to carry out the Durbin Watson test to examine the serial-correlation

# Section 3: Running Regression:

#1. 
#remove the rows with NA in Mortality and AQI:
ca_daycounty<-ca_daycounty|>
  filter(!is.na(Mortality) & !is.na(AQI))

lm1<-feols(Mortality~AQI|date+county_code,data=ca_daycounty)
summary(lm1)

#2. 
ca_daycounty <- ca_daycounty |>
  arrange(county_code, date) |>   # ensure sorted by county and time
  group_by(county_code) |>        # group by county
  mutate(AQI_lag1 = lag(AQI, n = 1)) |> 
  ungroup() 


lm_lag<-feols(Mortality~AQI+AQI_lag1|date+county_code,data=ca_daycounty)
summary(lm_lag)

# AQI: Controlling for yesterday's AQI, we expect that on average, an unit increase in AQI will lead to 0.528 unit increase in mortality
# AQI_lag1: Controlling for today's AQI, we expect that on average, an unit increase in Yesterday's AQI will lead to -0.0047 unit decrease in Mortality Rate

#3.
ca_daycounty<-ca_daycounty|>
  mutate(CBSA=ifelse(!is.na(cbsacode),1,0))
lm3_interaction<-feols(Mortality~AQI+AQI*CBSA|date+county_name,data=ca_daycounty)

# Comparing with those regions that are not in CBSA, for the regions that are in the CBSA, the increase in mortality will be 0.006655 unit smaller for one unit increase in AQI. 


# Correction: The dataset does not include anything about CBSA, so it would be effectively 0.


#4. 
# it will be collinear with the county fixed effects. As the county_fixed effects is just a sequence of dummy variable for each single county. 

# Section 4

#1.

# we should include three lags to avoid omitted variable biases. 
#It matters that these variables may associate with your outcome. 
#Intuitively, the pollution from the yesterday may exist in the atomsphere for more than one day, which means it can continously generate harms to the citizens. The coefficient on these lags can verify this standpoints. 
#Also, the impact of pollution on health is a long term process, and the damages can be cumulative. From the estimate, we can understand the cumulative impact of pollutions on mortality. 

#2. 
# Yes, we will rule out omitted variable biases and reverse causality.
# Although we does not include other socio-economic covariates that are related to mortality,  the fixed effects have controlled for the regions, which can be a proxy to the related socio-economic factors.
# Also, we do not have the issue of reverse causality. 

# Additional:
#No, 1, Biased estimate: People reduces their exposure to the air when the quality is low; 2. Selection on Location


#3.
# Kills people who are going to die tomorrow: people who die tomorrow will be killed today:
# therefore, the coefficient on tomorrow: -10; The coefficient on today: +10
# plus and minus, the sum coefficient=0





