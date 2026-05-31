setwd("D:/Rclass")
coemissions <- read.csv("co2emission.csv")
install.packages("janitor")
library(janitor)
install.packages("car")
library(car)
library(tidyverse)
library(broom)
library(dplyr)

#Structure and Summary of Data
names(coemissions)
str(coemissions)
str_output <- capture.output(str(coemissions))
write.csv(data.frame(Structure = str_output),
          "structure.csv",
          row.names = FALSE)
summary(coemissions)
summary_output <- summary(coemissions)
write.csv(as.data.frame(summary_output),
          "summary.csv")

#DATA CLEANING
#Only keeping relevant variables 
coemission_panel <- coemissions[, c("Country.Name", "Time", "Agricultural.land....of.land.area...AG.LND.AGRI.ZS.",
                                    "Urban.population....of.total.population...SP.URB.TOTL.IN.ZS.",
                                    "Exports.of.goods.and.services....of.GDP...NE.EXP.GNFS.ZS.",
                                    "Imports.of.goods.and.services....of.GDP...NE.IMP.GNFS.ZS.",
                                    "Renewable.energy.consumption....of.total.final.energy.consumption...EG.FEC.RNEW.ZS.",
                                    "Fossil.fuel.energy.consumption....of.total...EG.USE.COMM.FO.ZS.",
                                    "Carbon.dioxide..CO2..emissions.excluding.LULUCF.per.capita..t.CO2e.capita...EN.GHG.CO2.PC.CE.AR5.")]

#Changing the Names of selected variables in dataset
names(coemission_panel) <- c("Country","Year","AgriculturalLand", "UrbanPopulation",
                             "TradeExport", "TradeImport", "RenewableEnergy",
                             "FossilFuel",
                             "CO2emissions")

#Converting ".." to NA values 
coemission_panel[coemission_panel == '..'] <- NA
summary(coemission_panel)

#converting characters to numeric
coemission_panel$AgriculturalLand<- as.numeric(coemission_panel$AgriculturalLand)
coemission_panel$TradeExport<- as.numeric(coemission_panel$TradeExport)
coemission_panel$TradeImport<- as.numeric(coemission_panel$TradeImport)
coemission_panel$UrbanPopulation <- as.numeric(coemission_panel$UrbanPopulation)
coemission_panel$RenewableEnergy<- as.numeric(coemission_panel$RenewableEnergy)
coemission_panel$FossilFuel<- as.numeric(coemission_panel$FossilFuel)
coemission_panel$CO2emissions <- as.numeric(coemission_panel$CO2emissions)
coemission_panel$Year <- as.numeric(coemission_panel$Year)
coemission_panel$Country <- as.factor(coemission_panel$Country)
summary(coemission_panel)


#Checking NA values in dataset
sum(is.na(coemission_panel)) #597 NA values


#Checking Fossil Fuel for negative values 
summary(coemission_panel$FossilFuel)   #-48.64 at singapore 2015, 166 na's

#Removing the negative value in fossil fuel 
coemission_panel$FossilFuel[coemission_panel$FossilFuel < 0 ] <- NA
summary(coemission_panel$FossilFuel) #167 NA Values


#IMPUTATION
#imputing variables using MICE
library(mice)

#exclude country and year for imputation process
impute <- mice(coemission_panel[,3:9], m=3, seed=1234)
coemissions_clean <- complete(impute, 1)

#to include country and year after imputation for panel analysis 
coemissions_clean$Country <- coemission_panel$Country
coemissions_clean$Year <- coemission_panel$Year


#Rechecking if any NA values are still in the dataset after imputation
sum(is.na(coemissions_clean))  #23 Na values

#Na Value in Year
sum(is.na(coemissions_clean$Year))
which(is.na(coemissions_clean$Year))
#Remove Na values from Year
coemissions_clean <- coemissions_clean[!is.na(coemissions_clean$Year), ]



#TABLEAU FORECASTING DATASET
write.csv(coemissions_clean[, c("Country", "Year", "CO2emissions")],
          "co2_tableau.csv",
          row.names = FALSE)


#Descriptive statistics 
install.packages("psych")
library(psych)
describe(coemissions_clean[,1:9])
descriptive <- describe(coemissions_clean[,1:9])
write.csv(descriptive, "descriptive_data.csv", row.names = FALSE)
#Keeping selected statistics for reporting 
descriptive_statistics <- descriptive[, c("mean", "sd", "min", "max")]
write.csv(descriptive_statistics, "descriptive_data.csv", row.names = FALSE)
descriptive_statistics


#correlation 
cor_matrix <- cor(coemissions_clean[,1:7], use = "complete.obs")
write.csv(cor_matrix, "correlation_matrix.csv", row.names = FALSE)
#Correlation Visual
install.packages("corrplot")
library(corrplot)

colnames(cor_matrix) <- c(
  "Agriculture Land",
  "Urban Population",
  "Trade Export",
  "Trade Import",
  "Renewable Energy",
  "Fossil Fuel",
  "CO2 Emissions"
)

rownames(cor_matrix) <- colnames(cor_matrix)

corrplot(cor_matrix,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.9,
         tl.col = "black",
         title = "Correlation Matrix of Key Determinants of CO2 Emissions",
         mar = c(1,0,2,1),
         diag = FALSE)



#Saving Co2emission trend across Variable for R trend Analysis
write.csv(coemissions_clean, "trend_analysis.csv", row.names = FALSE )


#PANEL REGRESSION ANALYSIS
#Creating Panel data 
library(plm)
paneldata <-pdata.frame(coemissions_clean, index = c("Country", "Year"))
#Fixed Effect Model Analysis
fe_model <- plm(CO2emissions ~ AgriculturalLand + UrbanPopulation +
                  TradeExport + TradeImport +
                  RenewableEnergy + FossilFuel,
                data = paneldata,
                index = c("Country", "Year"), #to control the country and year
                model = "within") 

summary(fe_model)


#Random Effect Model Analysis
#Following a normal distribution
re_model <- plm(CO2emissions ~ AgriculturalLand + UrbanPopulation + 
                  TradeExport + TradeImport +
                  RenewableEnergy + FossilFuel,
                data = paneldata,
                index = c("Country", "Year"),
                model = "random")

summary(re_model)

#Hausman test results to compare results above to see if there are difference
phtest(fe_model, re_model)




#EKC TESTING 
#Create squared agriculture variable and urban population (EKC testing)
coemissions_clean$AgriculturalLand_sq <- coemissions_clean$AgriculturalLand^2
coemissions_clean$UrbanPopulation_sq <- coemissions_clean$UrbanPopulation^2

#RE model for EKC testing on Agricultural Land
re_ekc <- plm(CO2emissions ~ AgriculturalLand + AgriculturalLand_sq +
                UrbanPopulation + UrbanPopulation_sq +
                TradeExport + TradeImport +
                RenewableEnergy + FossilFuel,
              data = coemissions_clean,
              index = c("Country", "Year"),
              model = "random")

summary(re_ekc)


#Turning Point (Threshold)
coef_ekc <- coef(re_ekc)

#Agricultural Land Turning Point
agriculturallandturning_point <- -coef_ekc["AgriculturalLand"] /
  (2 * coef_ekc["AgriculturalLand_sq"])

agriculturallandturning_point #56.96016


#Urban Population Turning Point
urbanpopulationturning_point <- -coef_ekc["UrbanPopulation"] /
  (2 * coef_ekc["UrbanPopulation_sq"])

urbanpopulationturning_point #196.6536




#Convert models to tables
library(broom)
fe_results <- tidy(fe_model)
re_results <- tidy(re_model)
re_ekcresults <- tidy(re_ekc)
#saving to excel with combine results 
fe_results$model <- "Fixed Effects"
re_results$model <- "Random Effects"
re_ekcresults$model <- "Random Effect Model with EKC Testing on Agricultural Land and Urban Population"
combined_results <- bind_rows(
  fe_results, 
  re_results, 
  re_ekcresults
  )
write.csv(combined_results, "panel_model_results.csv", row.names = TRUE)


#Predicted CO2 from Agricultural land EKC model 
coemissions_clean$Predicted_CO2_Agri <- predict(re_ekc)

#Agricultural Land EKC curve
plot(coemissions_clean$AgriculturalLand, 
     coemissions_clean$CO2emissions,
     pch = 16,
     col = "blue",
     xlab = "Agricultural Land (% of land area)",
     ylab = "CO2 Emissions",
     main = "Agricultural Land EKC Curve")








#EKC CURVE
coemissions_clean$ <- predict(re_ekc)
plot(coemissions_clean$AgriculturalLand,
     coemissions_clean$CO2emissions,
     pch = 16,
     col = "blue",
     xlab = "Agricultural Land (% of land area)",
     ylab = "CO2 Emissions",
     main = "EKC-Type Curve for Agricultural Land")

# Add smooth quadratic curve
curve(
  coef(re_agri_ekc)[1] +
    coef(re_agri_ekc)[2]*x +
    coef(re_agri_ekc)[3]*x^2,
  
  add = TRUE,
  col = "red",
  lwd = 3
)


# Add curve line
lines(sort(coemissions_clean$AgriculturalLand),
      coemissions_clean$Predicted_CO2[order(coemissions_clean$AgriculturalLand)],
      col = "red",
      lwd = 2)

#To look at trend in each variables 
#average values across countries per year
install.packages("dplyr")
library(dplyr)
ts_data <- coemissions_clean %>%
  group_by(Year) %>%
  summarise(
    CO2emissions = mean(CO2emissions, na.rm = TRUE),
    AgriculturalLand= mean(AgriculturalLand, na.rm = TRUE),
    UrbanPopulation= mean(UrbanPopulation, na.rm = TRUE),
    TradeExport= mean(TradeExport, na.rm = TRUE),
    TradeImport= mean(TradeImport, na.rm = TRUE),
    RenewableEnergy= mean(RenewableEnergy, na.rm = TRUE),
    FossilFuel= mean(FossilFuel, na.rm = TRUE),
  )


#line graph of carbon emission trend 1990-2022
par(mfrow = c(1,1))
plot(ts_data$Year, ts_data$CO2emissions,
     type = "l",
     lwd = 2,
     col = "blue",
     xlab = "Year",
     ylab = "CO2 Emissions (t CO2e/capita)",
     main = "The trend of CO2 Emission across 32 Asian Countries (1990-2023)")

grid()
#add line 
abline(lm(CO2emissions ~ Year, data = ts_data),
       col = "red",
       lwd = 2,
       lty = 2)

legend("bottomright",
       legend = c("Trend Line", "CO2 Emissions (t CO2e/capita)"),
       col = c("red", "blue"),
       lwd = 2)

# Add points
key_points <- which(ts_data$Year %in% c(1990, 2005, 2008, 2009, 2012, 2015, 2022))

points(ts_data$Year[key_points], ts_data$CO2emissions[key_points],
       pch = 16, col = "blue")



# Add values next to points
text(ts_data$Year[key_points],
     ts_data$CO2emissions[key_points],
     labels = round(ts_data$CO2emissions[key_points], 2),
     pos = 1.0,       # above points
     cex = 1,
     col = "black")


write.csv(ts_data, "ts_data.csv", row.names = FALSE)


#trend for all variables 
par(mfrow = c(2,3))  # multiple graphs
plot(ts_data$Year, ts_data$AgriculturalLand, type="l", lwd=2, main="Agricultural Land", xlab="Year", ylab = "% of land area")
grid()
plot(ts_data$Year, ts_data$UrbanPopulation, type="l", lwd=2, main="Urban Population", xlab="Year", ylab = "% of total population")
grid()
plot(ts_data$Year, ts_data$TradeExport, type="l", lwd=2, main="Trade Export", xlab="Year", ylab = "% of GDP")
grid()
plot(ts_data$Year, ts_data$TradeImport, type="l", lwd=2, main="Trade Import", xlab="Year", ylab = "% of GDP")
grid()
plot(ts_data$Year, ts_data$RenewableEnergy, type="l", lwd=2, main="Renewable Energy Consumption", xlab="Year", ylab = "% of total final energy consumption")
grid()
plot(ts_data$Year, ts_data$FossilFuel, type="l", lwd=2, main="Fossil Fuel Consumption", xlab="Year", ylab = "% of total fossil fuel consumption")
grid()


#creating time series for emissions
install.packages("timeSeries")
install.packages("lmtest")
install.packages("forecast")
library(timeSeries)
library(lmtest)
library(forecast)
library(dplyr)


#FORECASTING
#Converting carbon emissions data into time series data
co2_ts <- ts(ts_data$CO2emissions, start = 1990, frequency = 1)
str(co2_ts)  

#when does the data start? 
start(co2_ts)
end(co2_ts)
#looking into the emission time series plot 
par(mfrow = c(1,1))
plot(co2_ts)
#log co2_ts is slightly diff from just co2_ts
plot(log(co2_ts))
#diff co2_ts
plot(diff(co2_ts))
plot(diff(log(co2_ts)))


#ADF Test to test stationery
#to show results between two variables is strong or weak
#if variables is not stationary, take log 
 
library(tseries)
adf.test(co2_ts)

#adf.test shows that co2 is not stationary, means are changing, trend is increasing overtime
#to make co2 stationery before ARIMA
diff_co2 <- diff(co2_ts)
adf.test(diff_co2) #still not stationary


#ADF Second difference
diff2_co2 <- diff(diff_co2)
adf.test(diff2_co2) #stationary


#ARIMA FORECASTING
#d 2 because of 2nd difference from ADF Test
library(forecast)
#take this 
fitarima <- arima(co2_ts, c(0,2,1))
pred <- predict(fitarima, n.ahead = 15)
pred_ts <- ts(pred$pred,
              start = end(co2_ts) [1] + 1,
              frequency = 1)

#forecasting colour is blue and actual is red 
ts.plot(co2_ts, pred_ts, 
        col = c("red", "blue"),
        lwd = 3,
        xlab = "Year",
        ylab = "CO2 Emissions (t CO2e/capita)",
        main = "Forecast of Emissions Across Asia for the next 15 Years")
grid()
legend("bottomright",
       legend = c("Past Emissions Trend", "Forecasted Emissions"),
       col = c("red", "blue"),
       lwd = 3)


#forecast table 
years <- 2024:2038
forecast_table <- cbind(
  Year = years,
  Predicted_CO2 = round(pred$pred, 2),
  Lower_95 = round(pred$pred - 1.96*pred$se, 2),
  Upper_95 = round(pred$pred + 1.96*pred$se, 2)
)

#View table 
print(forecast_table)
#save in excel 
write.csv(forecast_table, "CO2_forecast_15years.csv", row.names = FALSE)

#END OF ANALYSIS 


