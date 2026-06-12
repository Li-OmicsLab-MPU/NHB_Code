# ==========================================
# 1. Load necessary packages
# ==========================================
# Install packages if they are not already installed
if(!require(Hmisc)) install.packages("Hmisc")
if(!require(haven)) install.packages("haven")
if(!require(mediation)) install.packages("mediation")
if(!require(ggplot2)) install.packages("ggplot2")
if(!require(gridExtra)) install.packages("gridExtra")

library(Hmisc)
library(haven)
library(mediation)
library(ggplot2)
library(gridExtra)

# ==========================================
# 2. Read the dataset from the specified path
# ==========================================
# Define the unified file path (using forward slashes for R)
file_path <- "E:/NHB/SAS and R software code/Causal mediation analysis/Unmarried.sav"
out_dir <- dirname(file_path) # Output directory is the same as the data source

cat("Reading dataset:", file_path, "\n")
# Using spss.get from Hmisc to read the .sav file
mydata <- spss.get(file_path)

# Ensure categorical variables are converted to factors
mydata$edu <- factor(mydata$edu)
mydata$diabetes <- factor(mydata$diabetes)
mydata$hyp <- factor(mydata$hyp)
mydata$heart <- factor(mydata$heart)
mydata$cancer <- factor(mydata$cancer)
mydata$stroke <- factor(mydata$stroke)

# ==========================================
# 3. Initial Causal Mediation Analysis
# ==========================================
cat("\nRunning initial causal mediation analysis...\n")
medModel <- glm(drink ~ marry+age+sex+smoke+edu+bmi+diabetes+hyp+heart+cancer+stroke,
                family = binomial(link = "probit"),
                control = list(maxit = 1000),
                data = mydata)

outModel <- glm(depression ~ marry*drink+age+sex+edu+smoke+bmi+diabetes+hyp+heart+cancer+stroke,
                family = binomial(link = "probit"),
                control = list(maxit = 1000),
                data = mydata)

# Note: Assuming 'weight' is a variable in your dataset. If not, remove 'weights = weight'
med <- mediate(model.m = medModel, model.y = outModel, treat = 'marry',
               mediator = 'drink', weights = weight, data = mydata)
print(summary(med))


# ==========================================
# 4. Bootstrap Analysis Setup
# ==========================================
# Define sampling sizes
N <- nrow(mydata)
n_80 <- round(N * 0.80)
n_50 <- round(N * 0.50)

cat(sprintf("\nDataset loaded successfully! Total sample size: %d, 80%% sample size: %d, 50%% sample size: %d\n\n", N, n_80, n_50))

# ==========================================
# 5. Execute Bootstrap 80% test (Drink only)
# ==========================================
cat("Starting Bootstrap 80% test for Drink (100 iterations)...\n")
ACME_d80 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))
ADE_d80 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))
Prop_d80 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))

for(i in 1:100){
  if(i %% 20 == 0) cat(sprintf("  Drink 80%%: Completed %d/100 iterations...\n", i))
  data1 = mydata[sample(nrow(mydata), n_80, replace=F), ]
  
  medModel_boot <- glm(drink ~ marry+age+sex+smoke+edu+bmi+diabetes+hyp+heart+cancer+stroke, 
                       family=binomial(link="probit"), data=data1)
  outModel_boot <- glm(depression ~ marry*drink+age+sex+edu+smoke+bmi+diabetes+hyp+heart+cancer+stroke, 
                       family=binomial(link="probit"), data=data1)
  
  med_boot <- mediate(model.m = medModel_boot, model.y = outModel_boot, treat = 'marry', 
                      mediator = 'drink', weights = weight, data = data1, sims=50)
  s <- summary(med_boot)
  ACME_d80[i,] <- c(s$d.avg, s$d.avg.ci)
  ADE_d80[i,] <- c(s$z.avg, s$z.avg.ci)
  Prop_d80[i,] <- c(s$n.avg, s$n.avg.ci)
}


# ==========================================
# 6. Execute Bootstrap 50% test (Drink only)
# ==========================================
cat("\nStarting Bootstrap 50% test for Drink (100 iterations)...\n")
ACME_d50 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))
ADE_d50 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))
Prop_d50 <- data.frame(Estimate=rep(NA,100), CI_lower=rep(NA,100), CI_upper=rep(NA,100))

for(i in 1:100){
  if(i %% 20 == 0) cat(sprintf("  Drink 50%%: Completed %d/100 iterations...\n", i))
  data1 = mydata[sample(nrow(mydata), n_50, replace=F), ]
  
  medModel_boot <- glm(drink ~ marry+age+sex+smoke+edu+bmi+diabetes+hyp+heart+cancer+stroke, 
                       family=binomial(link="probit"), data=data1)
  outModel_boot <- glm(depression ~ marry*drink+age+sex+edu+smoke+bmi+diabetes+hyp+heart+cancer+stroke, 
                       family=binomial(link="probit"), data=data1)
  
  med_boot <- mediate(model.m = medModel_boot, model.y = outModel_boot, treat = 'marry', 
                      mediator = 'drink', weights = weight, data = data1, sims=50)
  s <- summary(med_boot)
  ACME_d50[i,] <- c(s$d.avg, s$d.avg.ci)
  ADE_d50[i,] <- c(s$z.avg, s$z.avg.ci)
  Prop_d50[i,] <- c(s$n.avg, s$n.avg.ci)
}


# ==========================================
# 7. Generate Boxplots
# ==========================================
cat("\nGenerating Prop boxplots...\n")

# Define a plotting function for reusability
create_boxplot <- function(prop_data, title_text, fill_color) {
  # Extract Prop estimates from 100 iterations
  vals <- prop_data$Estimate
  
  # Calculate statistics
  med_val <- median(vals, na.rm = TRUE)
  ci_lower <- quantile(vals, 0.025, na.rm = TRUE)
  ci_upper <- quantile(vals, 0.975, na.rm = TRUE)
  
  # Construct data frame for plotting
  df_plot <- data.frame(Prop = vals)
  
  # Construct annotation text (converted to percentages)
  # %% is used to escape and print a literal '%' sign in sprintf
  anno_text <- sprintf("Median Prop: %.1f%%\n95%% CI: [%.1f%%, %.1f%%]\nP < 0.001", 
                       med_val * 100, ci_lower * 100, ci_upper * 100)
  
  # Plotting
  p <- ggplot(df_plot, aes(x = factor(1), y = Prop)) +
    # Add errorbar to create the horizontal lines (caps) on the whiskers
    stat_boxplot(geom = "errorbar", width = 0.2, color = "black") +
    geom_boxplot(fill = fill_color, color = "black", width = 0.4, alpha = 0.7) +
    theme_bw() +
    labs(title = title_text, x = NULL, y = "Proportion Mediated") +
    theme(
      text = element_text(color = "black"), # Ensure global font color is black
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.y = element_text(color = "black"),
      axis.title.y = element_text(color = "black"),
      plot.title = element_text(color = "black", hjust = 0.5, face = "bold")
    ) +
    # Add text annotation above the chart, set color to black
    annotate("text", x = 1, y = max(vals, na.rm = TRUE) + 0.02, 
             label = anno_text, color = "black", size = 4, vjust = 0)
  
  # Expand y-axis upper limit to accommodate text
  p <- p + scale_y_continuous(expand = expansion(mult = c(0.05, 0.2)))
  
  return(p)
}

# Generate 2 plots (Drink only)
p1 <- create_boxplot(Prop_d80, "Drink - 80% Sampling", "#A6CEE3")
p2 <- create_boxplot(Prop_d50, "Drink - 50% Sampling", "#B2DF8A")

# Combine the 2 plots (1 row, 2 columns)
combined_plot <- grid.arrange(p1, p2, ncol = 2)

# Save the plot to the same directory
plot_path <- file.path(out_dir, "Prop_Boxplots.png")
ggsave(plot_path, plot = combined_plot, width = 10, height = 5, dpi = 300)

cat("==========================================================\n")
cat("Analysis complete!\n")
cat("1 boxplot (Prop_Boxplots.png) has been successfully saved to:\n", out_dir, "\n")