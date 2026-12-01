#####
#Setting Up
data <- read.csv("cleaned_data.csv")

#Make it so that each data point is labeled based on its geographic name
rownames(data) <- data$Geography
data <- data[, -13] # remove the geographic name from the df

library(car)
# Correct MedianAge values recorded in months
data$MedianAge[data$MedianAge > 100] <-
  data$MedianAge[data$MedianAge > 100] / 12

#correct the AvgHouseholdSize
data$AvgHouseholdSize[data$AvgHouseholdSize < 1] <-
  data$AvgHouseholdSize[data$AvgHouseholdSize < 1] * 100

full_model_VIF_and_Assumptions_edited <- lm(
  TARGET_deathRate ~
    avgAnnCount +
    incidenceRate +
    medIncome +
    popEst2015 +
    povertyPercent +
    studyPerCap +
    MedianAge +
    AvgHouseholdSize +
    PercentMarried +
    PctNoHS18_24 +
    PctHS18_24 +
    PctBachDeg18_24 +
    PctHS25_Over +
    PctBachDeg25_Over +
    PctUnemployed16_Over +
    PctPrivateCoverage +
    PctEmpPrivCoverage +
    PctPublicCoverage +
    PctWhite +
    PctBlack +
    PctAsian +
    PctOtherRace +
    PctMarriedHouseholds +
    BirthRate,
  data = data
)

#####
##Average Household Size
car::crPlot(full_model_VIF_and_Assumptions_edited, "AvgHouseholdSize")
#might not be an entirely linear relationship
#blue is our assumed linear relationship
#pink is relationship suggested by the data
#most of our data is clumped up before the dip

model_quadHousehold <- update(
  full_model_VIF_and_Assumptions_edited,
  . ~ . + I(AvgHouseholdSize^2)
)
car::crPlot(model_quadHousehold, "AvgHouseholdSize")
#this is good - gives us a closer matching pink and blue line!


par(mfrow = c(1, 2))
plot(model_quadHousehold, which = 1)
plot(model_quadHousehold, which = 3)
par(mfrow = c(1, 1))
#not great but let's see if it's worth it

summary(model_quadHousehold)$coefficients[
  c("AvgHouseholdSize", "I(AvgHouseholdSize^2)"), 
]
#good reason to include

car::vif(model_quadHousehold)
#as suspected multicolinearity problem
#center the data to address issue
data$HouseholdCentered <- data$AvgHouseholdSize -
  mean(data$AvgHouseholdSize, na.rm = TRUE)

model_quadCentered <- update(
  full_model_VIF_and_Assumptions_edited,
  . ~ . - AvgHouseholdSize +
    HouseholdCentered + I(HouseholdCentered^2),
  data = data
)
car::vif(model_quadCentered)

mean(data$AvgHouseholdSize)

summary(model_quadCentered)$coefficients[
  c("HouseholdCentered", "I(HouseholdCentered^2)"),
]
#just householdcentered is no longer significant but still include because of principle of hierarchy


#####

par(mfrow = c(1, 1))
car::crPlot(model_quadCentered, "incidenceRate")
#keep incidencerate linear

#####
#Look for others to investigate
par(mfrow = c(2, 3))

for (variable in c("medIncome",
                   "MedianAge",
                   "PercentMarried",
                   "PctPublicCoverage",
                   "PctBachDeg25_Over")) {
  car::crPlot(model_quadCentered, variable)
}

par(mfrow = c(1, 1))


#####
#Look into Median Income
#center the median Income
data$IncomeCentered <- data$medIncome -
  mean(data$medIncome, na.rm = TRUE)

#introduce squared term
model_quadIncome <- update(
  model_quadCentered,
  . ~ . - medIncome +
    IncomeCentered + I(IncomeCentered^2),
  data = data
)


summary(model_quadIncome)$coefficients[
  c("IncomeCentered", "I(IncomeCentered^2)"),
]
car::vif(model_quadIncome)

cor(data.frame(
  IncomeCentered = data$IncomeCentered,
  IncomeSquared = data$IncomeCentered^2,
  povertyPercent = data$povertyPercent
))

model_incomeCheck <- lm(
  TARGET_deathRate ~ IncomeCentered +
    I(IncomeCentered^2) + povertyPercent,
  data = data
)

car::vif(model_incomeCheck)



#see if it's improved our model
par(mfrow = c(1, 2))

plot(model_quadCentered, which = 3,
     main = "Linear Income")

plot(model_quadIncome, which = 3,
     main = "Quadratic Income")

par(mfrow = c(1, 1))
#no real improvement so keep it linear

#####
#Median Age
data$AgeCentered <- data$MedianAge -
  mean(data$MedianAge, na.rm = TRUE)
model_quadAge <- update(
  model_quadIncome,
  . ~ . - MedianAge +
    AgeCentered + I(AgeCentered^2),
  data = data
)
summary(model_quadAge)$coefficients[
  c("AgeCentered", "I(AgeCentered^2)"),
]

car::vif(model_quadAge)

#####
#save all the work
# Export cleaned data with centered predictors
write.csv(data, "Full_Edited_Model.csv", row.names = TRUE)
