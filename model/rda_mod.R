# Load Libraries ----------------------------------------------------------

library(vegan)
library(permute)

# Create Function to Run Redundancy Analysis (RDA) ------------------------

# Fit a partial RDA, set up restricted permutations, and run diagnostics and summaries
# Returns a list with the RDA model, permutation design, and ANOVA
run_rda <- function(comm_mat,
                    data,
                    fixed,
                    cond,
                    blocks,
                    nperm,
                    scale = FALSE,
                    verbose = TRUE) {
  
  # Build RDA formula
  rhs <- if (!is.null(cond) && nzchar(cond)) {
    paste0(fixed, " + Condition(", cond, ")")
  } else {
    fixed
  }
  
  f_rda <- as.formula(paste("comm_mat ~", rhs))
  
  # Fit RDA model
  mod <- vegan::rda(
    f_rda,
    data = data,
    scale = scale
  )
  
  # Define permutation structure
  block_vec <- if (!is.null(blocks) && nzchar(blocks)) {
    eval(parse(text = blocks), envir = data)
  } else {
    NULL
  }
  
  perm <- permute::how(
    nperm = nperm,
    blocks = block_vec
  )
  
  # Run permutation tests
  aov_global <- vegan::anova.cca(
    mod,
    permutations = perm
  )
  
  aov_margin <- vegan::anova.cca(
    mod,
    by = "margin",
    permutations = perm
  )
  
  aov_axis <- vegan::anova.cca(
    mod,
    by = "axis",
    permutations = perm
  )
  
  if (verbose) {
    
    resp_name <- deparse(substitute(comm_mat))
    
    section <- function(x) {
      cat("\n==========", resp_name, "-", x, "==========\n")
    }
    
    section("MODEL FORMULA")
    print(f_rda)
    
    section("PERMUTATION STRUCTURE")
    cat("Blocks:", blocks, "\n")
    cat("Permutations:", nperm, "\n")
    
    section("MODEL DIAGNOSTICS")
    print(vegan::vif.cca(mod))
    print(vegan::RsquareAdj(mod))
    
    section("PERMUTATION TESTS")
    
    cat("\n--- Global Model ---\n")
    print(aov_global)
    
    cat("\n--- Marginal Terms ---\n")
    print(aov_margin)
    
    cat("\n--- Constrained Axes ---\n")
    print(aov_axis)
    
    section("MODEL SUMMARY")
    print(summary(mod))
  }
  
  invisible(list(
    mod = mod,
    perm = perm,
    aov_global = aov_global,
    aov_margin = aov_margin,
    aov_axis = aov_axis
  ))
}