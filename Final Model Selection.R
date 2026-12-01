# ==========================================
# MODEL SELECTION
# ==========================================

library(car)
library(MASS)

# Import cleaned data
data <- read.csv("Full_Edited_Model.csv", row.names = 1)

# Reconstruct full candidate model
full_model_final <- lm(
  TARGET_deathRate ~
    avgAnnCount +
    incidenceRate +
    medIncome + I(medIncome^2) +
    popEst2015 +
    povertyPercent +
    studyPerCap +
    PercentMarried +
    PctNoHS18_24 +
    PctHS18_24 +
    PctBachDeg18_24 +
    PctHS25_Over +
    PctBachDeg25_Over +
    PctUnemployed16_Over +
    PctPrivateCoverage +
    PctWhite +
    PctBlack +
    PctAsian +
    PctOtherRace +
    PctMarriedHouseholds +
    BirthRate +
    HouseholdCentered + I(HouseholdCentered^2) +
    AgeCentered + I(AgeCentered^2),
  data = data
)

# ==========================================
# HIERARCHICAL MODEL SELECTION FUNCTION
# ==========================================

# Define quadratic terms and their required linear terms
hierarchy <- c(
  "I(medIncome^2)" = "medIncome",
  "I(HouseholdCentered^2)" = "HouseholdCentered",
  "I(AgeCentered^2)" = "AgeCentered"
)

# Check whether a model satisfies hierarchy
valid_hierarchy <- function(terms) {
  for (quadratic in names(hierarchy)) {
    linear <- hierarchy[[quadratic]]
    
    if (quadratic %in% terms && !(linear %in% terms)) {
      return(FALSE)
    }
  }
  
  return(TRUE)
}

# Use the same observations for every candidate model
selection_data <- model.frame(full_model_final)
selection_data <- data[complete.cases(
  data[, all.vars(formula(full_model_final))]
), ]

# Refit full and null models on identical observations
model_selection_full <- lm(
  formula(full_model_final),
  data = selection_data
)

model_null <- lm(
  TARGET_deathRate ~ 1,
  data = selection_data
)

# All possible candidate terms
full_terms <- attr(terms(model_selection_full), "term.labels")

# Hierarchical stepwise selection
hierarchical_step <- function(start_model, direction, k) {
  
  current_model <- start_model
  
  repeat {
    
    current_terms <- attr(terms(current_model), "term.labels")
    
    current_score <- AIC(current_model, k = k)
    best_score <- current_score
    best_model <- current_model
    
    candidates <- list()
    
    # Consider adding one term
    if (direction %in% c("forward", "both")) {
      
      for (term in setdiff(full_terms, current_terms)) {
        candidates[[paste("Add", term)]] <-
          c(current_terms, term)
      }
    }
    
    # Consider removing one term
    if (direction %in% c("backward", "both")) {
      
      for (term in current_terms) {
        candidates[[paste("Remove", term)]] <-
          setdiff(current_terms, term)
      }
    }
    
    # Evaluate only models satisfying hierarchy
    for (candidate_terms in candidates) {
      
      if (!valid_hierarchy(candidate_terms)) {
        next
      }
      
      candidate_formula <- reformulate(
        if (length(candidate_terms) == 0) "1" else candidate_terms,
        response = "TARGET_deathRate"
      )
      
      candidate_model <- lm(
        candidate_formula,
        data = selection_data
      )
      
      candidate_score <- AIC(candidate_model, k = k)
      
      if (candidate_score < best_score - 1e-8) {
        best_score <- candidate_score
        best_model <- candidate_model
      }
    }
    
    # Stop when no improvement is possible
    if (best_score >= current_score - 1e-8) {
      break
    }
    
    current_model <- best_model
  }
  
  return(current_model)
}





# ==========================================
# AIC AND BIC MODEL SELECTION
# ==========================================

n <- nobs(model_selection_full)

# Backward AIC
model_backward_AIC <- hierarchical_step(
  model_selection_full,
  direction = "backward",
  k = 2
)

# Forward AIC
model_forward_AIC <- hierarchical_step(
  model_null,
  direction = "forward",
  k = 2
)

# Stepwise AIC
model_stepwise_AIC <- hierarchical_step(
  model_null,
  direction = "both",
  k = 2
)

# Backward BIC
model_backward_BIC <- hierarchical_step(
  model_selection_full,
  direction = "backward",
  k = log(n)
)

# Forward BIC
model_forward_BIC <- hierarchical_step(
  model_null,
  direction = "forward",
  k = log(n)
)

# Stepwise BIC
model_stepwise_BIC <- hierarchical_step(
  model_null,
  direction = "both",
  k = log(n)
)




# ==========================================
# MODEL COMPARISON
# ==========================================

models <- list(
  Full = model_selection_full,
  Backward_AIC = model_backward_AIC,
  Forward_AIC = model_forward_AIC,
  Stepwise_AIC = model_stepwise_AIC,
  Backward_BIC = model_backward_BIC,
  Forward_BIC = model_forward_BIC,
  Stepwise_BIC = model_stepwise_BIC
)

comparison <- data.frame(
  Predictors = sapply(models, function(m) length(coef(m)) - 1),
  R_squared = sapply(models, function(m) summary(m)$r.squared),
  Adjusted_R_squared = sapply(models, function(m) summary(m)$adj.r.squared),
  RSS = sapply(models, deviance),
  AIC = sapply(models, AIC),
  BIC = sapply(models, BIC)
)

round(comparison, 4)






# ==========================================
# SELECTED VARIABLES BY MODEL
# ==========================================

for (name in names(models)) {
  
  cat("\n", name, "\n", sep = "")
  cat("-------------------------\n")
  
  vars <- sort(attr(terms(models[[name]]), "term.labels"))
  
  cat(vars, sep = "\n")
  
  cat("\nTotal predictors:", length(vars), "\n")
}





# ==========================================
# VARIABLE COMPARISON TABLE
# ==========================================

variables <- lapply(models, function(m) {
  attr(terms(m), "term.labels")
})

all_variables <- sort(unique(unlist(variables)))

variable_comparison <- data.frame(
  Predictor = all_variables
)

for (name in names(variables)) {
  variable_comparison[[name]] <- ifelse(
    all_variables %in% variables[[name]], "Yes", "-"
  )
}

variable_comparison <- rbind(
  variable_comparison,
  c("TOTAL", sapply(variables, length))
)

print(variable_comparison, row.names = FALSE)





sapply(models, function(m) {
  valid_hierarchy(attr(terms(m), "term.labels"))
})