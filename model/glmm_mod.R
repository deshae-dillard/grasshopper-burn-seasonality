# Load Libraries ----------------------------------------------------------

library(glmmTMB)
library(DHARMa)
library(performance)
library(car)


# Create Function to Run Generalized Linear Mixed Model (GLMM) ------------

# Fit full and null GLMM, then run diagnostics, comparison and summaries
# Return list with full model, null model and residual simulation
run_glmm <- function(response, 
                     data, 
                     fixed,
                     random,
                     func,
                     verbose = TRUE) {
  
  # Build formulas from user-defined effects
  f_full <- as.formula(paste(response, "~", fixed, "+", random))
  f_null <- as.formula(paste(response, "~ 1 +", random))
  
  # Fit models
  full <- glmmTMB(f_full, family = func, data = data)
  null <- glmmTMB(f_null, family = func, data = data)
  
  # Residual simulation
  sim <- simulateResiduals(full)
  
  if (verbose) {
    section <- function(x) cat("\n==========", response, "-", x, "==========\n")
    
    section("MODEL FIT")
    plot(sim)
    print(testDispersion(sim))
    print(testZeroInflation(sim))
    
    section("MODEL COMPARISON")
    print(drop1(full))
    print(AIC(null, full))
    print(anova(null, full))
    
    section("MODEL SUMMARY")
    print(summary(full))
    print(r2_nakagawa(full))
    print(Anova(full))
    print(confint(full, parm = "beta_"))
  }
  
  invisible(list(
    full = full,
    null = null,
    sim = sim,
    formula_full = f_full,
    formula_null = f_null
  ))
}