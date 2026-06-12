# ==============================================================================
# 1. Overall Meta-Analysis (Unmarried vs. Married)
# ==============================================================================

# Load Hmisc package to read SPSS data files
library(Hmisc)

# Import the overall dataset
mydata = spss.get("E:/NHB/SAS and R software code/② Meta-analysis/meta.sav")

# Load the meta package for conducting meta-analysis
library(meta)

# Perform a basic meta-analysis for binary outcomes
# event.e / n.e: events and total sample size in the experimental group
# event.c / n.c: events and total sample size in the control group
# sm="OR": specifies the summary measure as Odds Ratio
metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR")

# Perform the meta-analysis again, this time saving it to object 'm' 
# and assigning study labels using the 'Survey' column
m <- metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR",
             studlab = paste(Survey))

# Generate a forest plot to visualize the meta-analysis results
# comb.fixed=FALSE: hides the fixed-effects model (only displays random-effects)
# xlim and at: define the x-axis limits and specific tick marks
# digits.pval.Q and digits.tau2: set the number of decimal places for heterogeneity statistics
forest(m, comb.fixed=FALSE, xlim = c(0.5,6), at=c(0.5,1, 3,6), digits.pval.Q = 3, digits.tau2 = 3)

# Perform a leave-one-out sensitivity analysis (influence analysis)
# pooled="random" specifies that the random-effects model should be used
metainf(m, pooled="random")


# ==============================================================================
# 2. Meta-Analysis for "Single" Group
# ==============================================================================

library(Hmisc)
# Import the dataset for the single group
mydata = spss.get("E:/NHB/SAS and R software code/② Meta-analysis//single.sav")

library(meta)
# Perform basic meta-analysis for binary outcomes (Odds Ratio)
metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR")

# Save the meta-analysis model with study labels
m <- metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR",
             studlab = paste(Survey))

# Generate the forest plot for the single group
forest(m, comb.fixed=FALSE, xlim = c(0.5,6), at=c(0.5,1, 3,6), digits.pval.Q = 3, digits.tau2 = 3)

# Conduct leave-one-out sensitivity analysis using the random-effects model
metainf(m, pooled="random")


# ==============================================================================
# 3. Meta-Analysis for "Divorced" Group
# ==============================================================================

library(Hmisc)
# Import the dataset for the divorced group
mydata = spss.get("E:/NHB/SAS and R software code/② Meta-analysis//divorced.sav")

library(meta)
# Perform basic meta-analysis for binary outcomes (Odds Ratio)
metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR")

# Save the meta-analysis model with study labels
m <- metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR",
             studlab = paste(Survey))

# Generate the forest plot for the divorced group
forest(m, comb.fixed=FALSE, xlim = c(0.5,6), at=c(0.5,1, 3,6), digits.pval.Q = 3, digits.tau2 = 3)

# Conduct leave-one-out sensitivity analysis using the random-effects model
metainf(m, pooled="random")


# ==============================================================================
# 4. Meta-Analysis for "Widowed" Group
# ==============================================================================

library(Hmisc)
# Import the dataset for the widowed group
mydata = spss.get("E:/NHB/SAS and R software code/② Meta-analysis//widowed.sav")

library(meta)
# Perform basic meta-analysis for binary outcomes (Odds Ratio)
metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR")

# Save the meta-analysis model with study labels
m <- metabin(event.e, n.e, event.c, n.c, data=mydata, sm="OR",
             studlab = paste(Survey))

# Generate the forest plot for the widowed group
forest(m, comb.fixed=FALSE, xlim = c(0.5,6), at=c(0.5,1, 3,6), digits.pval.Q = 3, digits.tau2 = 3)

# Conduct leave-one-out sensitivity analysis using the random-effects model
metainf(m, pooled="random")