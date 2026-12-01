data <- read.csv("cleaned_data.csv")

#Make it so that each data point is labeled based on its geographic name
rownames(data) <- data$Geography
data <- data[, -13] # remove the geographic name from the df

library(car)
# Correct MedianAge values recorded in months
data$MedianAge[data$MedianAge > 100] <-
  data$MedianAge[data$MedianAge > 100] / 12


full_model_VIFedited <- lm(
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






#Next Check Cook's Distances
# Number of potentially influential observations
plot(full_model_VIFedited)
max(cooks.distance(full_model_VIFedited))
#A Residuals vs Leverage plot was examined to identify potentially influential observations. 
#The maximum Cook's distance was 0.0691, and no observations exceeded the 0.5 or 1. 
#So don't remove any observations.





#Check Plot
plot(full_model_VIFedited, which = 1)
#very linear around where most of our observations are, with a slight increase in slope towards the right where there are fewer observations
#linear assumption looks okay

#no clear fan shaped patterns that would indicate heteroskedasticity

plot(full_model_VIFedited, which = 2)
#concerned about if normality is violated

plot(full_model_VIFedited, which = 3)
#not very horizontal
#seems quite horizontal between 130-210 or so, but then increases
#concerned about if our constant variance assumption now

#because we suspect issue with constant variance assumption, we have an issue with heteroskedasticity
#we use weighted least squares when weight is known, but here weight isn't known
# use variance stabilizing transformation - Box-Cox in R

library(MASS)

#graph
boxcox(full_model_VIFedited,
       lambda = seq(-2, 2, by = 0.01))

#figure out the actual peak, ie lambda with highest log-likelihood
bc <- boxcox(full_model_VIFedited,
             lambda = seq(-2, 2, by = 0.001),
             plotit = FALSE)

lambda_opt <- bc$x[which.max(bc$y)] #identifies the location of the max y (log-likelihood), then finds that corresponding x (lambda)

lambda_opt
#gives us 0.741
#so using the box-cox transformation formula: ( y^lambda - 1 ) / lambda
#same as y^lambda, we transform our model:

model_BoxCox <- update(
  full_model_VIFedited,
  I(TARGET_deathRate^0.741) ~ .
)



# Display plots side by side
par(mfrow = c(1, 2))
# Original model
plot(full_model_VIFedited, which = 3,
     main = "Before Box-Cox")
# Transformed model
plot(model_BoxCox, which = 3,
     main = "After Box-Cox")
# Reset plotting layout
par(mfrow = c(1, 1))
#we see this hgelps somewhat but still an odd U shape, this is a relatively minor transformation though so it's understandable to not have dramatic results

#before continuing with this model, let's check normality
par(mfrow = c(1, 2))
plot(full_model_VIFedited, which = 2,
     main = "Before Box-Cox")
plot(model_BoxCox, which = 2,
     main = "After Box-Cox")
par(mfrow = c(1, 1))
#still pretty much the same, so this transformation gave us a slight improvement in variance not at the cost of normality


#use Breusch-Pagan Test
library(lmtest)
# Before Box-Cox
bptest(full_model_VIFedited)
# After Box-Cox
bptest(model_BoxCox)
#higher BP means it's worse!! So we tried to fix the heteroskedasticity but were unsuccessful





# Extract the data used in our regression
model_data <- model.frame(full_model_VIFedited)
# Extract residuals
res <- residuals(full_model_VIFedited)
# Display six plots at a time
par(mfrow = c(2, 3))
# Plot residuals against each predictor
for (variable in names(model_data)[-1]) {
  plot(model_data[[variable]], res,
       xlab = variable,
       ylab = "Residuals",
       main = variable,
       pch = 1,
       cex = 0.5)
  
  abline(h = 0, col = "red", lty = 2)
}
par(mfrow = c(1, 1))
#several have fan-shaped pattern we can investigate
#but first note AvgHouseholdSize seems to have a lot around 0? This bears investigation







#Looking into AvgHouseholdSize
summary(data$AvgHouseholdSize)

sum(data$AvgHouseholdSize == 0, na.rm = TRUE)

data[data$AvgHouseholdSize == 0,
     c("AvgHouseholdSize", "popEst2015")]
#get a minimum household size of 0.0221? This doesn't quite make sense. . .
#It's an average but the smallest possible household size is 1 so how could some have averages less than 1?

# Count potentially incorrect values
sum(data$AvgHouseholdSize < 1, na.rm = TRUE)

# Examine affected counties
data[data$AvgHouseholdSize < 1,
     c("AvgHouseholdSize", "popEst2015")]
#looked into census data for 3 of the counties and shows strong evidence of a scaling error
#multiply the entries that are <1 by 100 and store
data$AvgHouseholdSize[data$AvgHouseholdSize < 1] <-
  data$AvgHouseholdSize[data$AvgHouseholdSize < 1] * 100

summary(data$AvgHouseholdSize)




#now that we've changed AvgHouseholdSize, we must go back and check
full_model_VIFedited <- lm(
  formula(full_model_VIFedited),
  data = data
)

car::vif(full_model_VIFedited)
#as suspected VIF increased, deciding to keep for now since the only one over 10 was already quite high

par(mfrow = c(2, 2))
plot(full_model_VIFedited)
par(mfrow = c(1, 1))
#no major changes so can continue


library(MASS)

bc <- boxcox(
  full_model_VIFedited,
  lambda = seq(-2, 2, by = 0.01)
)

bc$x[which.max(bc$y)]
#new lambda of 0.74
model_BoxCox <- update(
  full_model_VIFedited,
  I(TARGET_deathRate^0.74) ~ .
)
par(mfrow = c(1, 2))

plot(full_model_VIFedited, which = 3,
     main = "Original OLS")

plot(model_BoxCox, which = 3,
     main = "Box-Cox Transformation")

par(mfrow = c(1, 1))







#back to looking at residual plots
model_data <- model.frame(full_model_VIFedited)
res <- residuals(full_model_VIFedited)

par(mfrow = c(2, 3))
for (variable in names(model_data)[-1]) {
  plot(
    model_data[[variable]], res,
    xlab = variable,
    ylab = "Residuals",
    main = variable,
    pch = 1,
    cex = 0.5
  )
  abline(h = 0, col = "red", lty = 2)
  lines(lowess(model_data[[variable]], res),
        col = "blue", lwd = 2)
}
par(mfrow = c(1, 1))






#let's look closer at popEst2015 and avgAnnCount since both are very dramatic funnel shapes
par(mfrow = c(1, 2))

for (variable in c("popEst2015", "avgAnnCount")) {
  
  x <- log(model_data[[variable]])
  
  plot(x, res,
       xlab = paste("log of", variable),
       ylab = "Residuals",
       main = variable,
       pch = 1,
       cex = 0.5)
  
  abline(h = 0, col = "red", lty = 2)
  lines(lowess(x, res), col = "blue", lwd = 2)
}

par(mfrow = c(1, 1))
#suspicious vertical line in avgAnnCount - meaning that many counties with different residuals are reporting the same number of cancer cases
#investigate further
head(sort(table(data$avgAnnCount),
          decreasing = TRUE), 10)
#this output is very suspicious, why is one observation a decimial and the others are integers?
summary(data$avgAnnCount)

suspect_counties <- data[
  abs(data$avgAnnCount - 1962.667684) < 0.0001,
  c("avgAnnCount", "popEst2015", "incidenceRate")
]

head(suspect_counties, 20)
summary(suspect_counties)
#this is very suspicious, how is Esmeralda County's avgAnnCount larger than it's population??

# Extract state names from county names
affected_states <- sub(
  ".*, ", "", rownames(suspect_counties)
)

sort(table(affected_states), decreasing = TRUE)
head(sort(table(data$incidenceRate),
          decreasing = TRUE), 10)
#this shows us that our 206 suspicious observations all appeared in the 209 counties of 3 states
#this leads us to believe that perhaps the data was unavailable in these states
#this is very bad since obviously incidence rate is very important for what we are modeling
#and we cannot just remove 3 entire states - thus introducing geographic selection bias


model_data <- model.frame(full_model_VIFedited)
res <- residuals(full_model_VIFedited)

suspect <- abs(model_data$avgAnnCount - 1962.667684) < 0.0001

# Compare residual summaries
summary(res[suspect])
summary(res[!suspect])

# Compare residual standard deviations
sd(res[suspect])
sd(res[!suspect])



boxplot(
  res[!suspect],
  res[suspect],
  names = c("Other counties", "Suspected imputation"),
  ylab = "Residuals",
  main = "Residuals by Suspected Imputation Status"
)

abline(h = 0, col = "red", lty = 2)






model_noImputed <- lm(
  formula(full_model_VIFedited),
  data = model_data[!suspect, ]
)
par(mfrow = c(1, 2))

plot(full_model_VIFedited, which = 3,
     main = "All Counties")

plot(model_noImputed, which = 3,
     main = "Without Suspected Imputation")

par(mfrow = c(1, 1))
#even removing doesn't change anything
#this was most likely calculated means for these states, like an average and that's why it's the same for all of them
