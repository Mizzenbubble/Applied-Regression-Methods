data <- read.csv("cleaned_data.csv")

#Make it so that each data point is labeled based on its geographic name
rownames(data) <- data$Geography
data <- data[, -13] # remove the geographic name from the df

plot(TARGET_deathRate ~ avgDeathsPerYear, data = data)

library(car)
full_model <- lm(TARGET_deathRate ~ ., data = data)
summary(full_model)
vif_values <- vif(full_model)
print(vif_values)

par(family = "Calibri", mar = c(11, 2, 2, 1) + 0.1)
# Quick visualization of VIF
barplot(vif_values, main = "VIF Values", col = "#217B7B", las = 2,  cex.names = 1.2)
abline(h = 10, col = "#B2CECB", lty = 2) # Threshold line
#here we can see that the variables with high VIFs are avgDeathsPerYear, popEst2015, MedianAgeFemale, PrivateCoverage, PctPublicCoverage, PctPublicCoverageAlone


plot(full_model)
#Residuals vs Fitted looks fine
#Q-Q plot indicates there might be really small tails in the data
#Scale-Location looks pretty good, the point on the far right seems to have a large influence
#Residuals vs Leverage has no points standing out beyond Cook's distance boundaries, meaning no single county is exerting undue influence on the model






# Population-related variables
cor(data[, c(
  "avgAnnCount",
  "avgDeathsPerYear",
  "popEst2015"
)], use = "complete.obs")

# Remove average annual deaths
model2 <- update(
  full_model,
  . ~ . - avgDeathsPerYear
)
# Examine the new VIFs
car::vif(model2)
#popEst2015 decreased by 18.17! It's okay to remove because our response variable is TARGET_deathRate which is the mean per capita (per 100,000 residents) cancer mortalities, so it makes sense that we've already captured this information
#don't want to use the number of deaths to predict the cancer death rate!
#can't give the model information about the very outcome of interest




# Insurance-related variables
cor(data[, c(
  "PctPrivateCoverage",
  "PctEmpPrivCoverage",
  "PctPublicCoverage",
  "PctPublicCoverageAlone"
)], use = "complete.obs")

#both PctPublicCoverage and PctPublicCoverageAlone measure public insurance coverage but one is more restrictive

#let's try removing PctPublicCoverageAlone
# Model 3: Remove public coverage alone
model3 <- update(
  model2,
  . ~ . - PctPublicCoverageAlone
)
# Examine VIFs
car::vif(model3)


# Alternative model: remove PctPublicCoverage instead
model3_alt <- update(
  model2,
  . ~ . - PctPublicCoverage
)

# Examine VIFs
car::vif(model3_alt)

#can see that slightly stronger justification for removing Alone! 







# Age-related variables
cor(data[, c(
  "MedianAge",
  "MedianAgeMale",
  "MedianAgeFemale"
)], use = "complete.obs")
#this is very odd that there is such a minor correlation when we would expect median age to almost be an average of the other two! 
#let's investigate further

summary(data$MedianAge) #as suspected! Max is 624 years old! 

data[data$MedianAge > 100 &
         !is.na(data$MedianAge), ] #here we have 30 counties with very high median ages

#get just the 30 entries and have it display all median ages
data[data$MedianAge > 100,
       c("MedianAge", "MedianAgeMale", "MedianAgeFemale")]
#it appears that it is a consistent difference - perhaps medianage was recorded in months but medianagemale and medianagefemale were recorded in years!

# Preserve original values
data$MedianAge_original <- data$MedianAge

# Correct suspected months-to-years errors
data$MedianAge[data$MedianAge > 100] <-
  data$MedianAge[data$MedianAge > 100] / 12



summary(data$MedianAge)
cor(
  data[, c(
    "MedianAge",
    "MedianAgeMale",
    "MedianAgeFemale"
  )],
  use = "complete.obs"
)
#looks much better / what we would expect

# Refit model3 using the corrected dataset
model3_corrected <- lm(
  formula(model3),
  data = data
)

# Examine updated VIFs
car::vif(model3_corrected)

barplot(vif(model3_corrected), main = "VIF Values", col = "steelblue", las = 2, cex.names = 0.7)
abline(h = 10, col = "red", lty = 2)
#wow! yeah now we see that for sure there is some redundancy there!
#let's keep only medianage and remove the sex specific median ages
model4 <- update(
  model3_corrected,
  . ~ . - MedianAgeMale - MedianAgeFemale
)

# Examine VIFs
car::vif(model4)

barplot(vif(model4), main = "VIF Values", col = "steelblue", las = 2, cex.names = 0.7, ylim = c(0, 15))
abline(h = 10, col = "red", lty = 2)
#can see that everything is below 10 now, but since we're here let's also look at some other closely related variables. . . 








# Income-related variables
cor(data[, c(
  "medIncome",
  "povertyPercent",
  "binnedInc"
)], use = "complete.obs")

#binnedInc and MedInc have high correlation, we lose some information from binning by putting into categories

# View income and assigned income bin side by side
head(data[, c("medIncome", "binnedInc")], 15)
#confirm that both represent same underlying income information, binned is just the categorized version of the information
#median income is easier to interpret so we will try keeping that one
model5 <- update(
  model4,
  . ~ . - binnedInc
)

car::vif(model5)

barplot(vif(model5), main = "VIF Values", col = "steelblue", las = 2, cex.names = 0.7, ylim = c(0, 15))
abline(h = 10, col = "red", lty = 2)

#only issue is this assumes linear relationship with our predictor, perhaps look into introducing nonlinear term later





#while none of the racial VIFs are >10, it's still something worth investigating
#if the sum of the racial percentages sum to 1 then an increase in one requires a decrease in another
race_total <- rowSums(
  data[, c(
    "PctWhite",
    "PctBlack",
    "PctAsian",
    "PctOtherRace"
  )]
)

summary(race_total)
#not a perfect sum to 100% but most do!
#Min sum to 11.23% is highly suspicious tho and requires further investigation
data[data$PctWhite + data$PctBlack +
       data$PctAsian + data$PctOtherRace < 90,
     c("PctWhite", "PctBlack", "PctAsian", "PctOtherRace")]
#we see that many are counties where there is a large percentage of the population that is Native American
#In U.S. Census racial classifications, American Indian and Alaska Native, Native Hawaiian and Other Pacific Islander, and Some Other Race are separate categories.
#Thus we cannot conclude that "PctOtherRace" represents the remaining racial groups after excluding our three variables: White, Black, Asian
#a bit unclear now since we aren't the ones who collected this data and cannot ask, for now we just keep it all

cor(data[, c(
  "PctWhite",
  "PctBlack",
  "PctAsian",
  "PctOtherRace"
)])
#not good to just remove, keep for now 



car::vif(model5)
