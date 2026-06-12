# ==============================================================================
# 1. Meta-Analysis and Moderator Analysis for "Unmarried" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata=spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/country/Unmarried.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data =mydata, append = TRUE)

args(rma)
# Overall model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.5492, 0.3695, 0.7288))
confint(res)

# ==========================================
# Pre-calculate the Moderator model to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(country), ref = "2"), data = dat)

# Draw a forest plot, leaving space at the bottom (ylim = c(-2.5, 11))
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 11), 
       at = log(c(0.1,1,3,6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 9.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 10.5, c("All others", "Married"))
text(-14, 9.5, "Dataset", pos = 4)
text(6, 8.5, "OR [95% CI]", pos = 2)

# ==========================================
# Extract the between-group difference results of the Moderator model and keep the required decimal places
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Modification: font = 2 (bold), cex = 0.95 (larger), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Other subgroup analyses
rma(yi, vi, data = dat, subset = (country == "1"))
rma(yi, vi, data = dat, subset = (country == "2"))
rma(yi, vi, mods = ~factor(country) - 1, data = dat)
print(res_mod)



# ==============================================================================
# 2. Meta-Analysis and Moderator Analysis for "Divorced" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata=spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/country/divorced.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data =mydata, append = TRUE)

args(rma)
# Overall model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

library(metafor)
library(Hmisc)

mydata=spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/country/divorced.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data =mydata, append = TRUE)

args(rma)
# Overall model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.6253, 0.3506, 0.9000))
confint(res)

# ==========================================
# Pre-calculate the Moderator model to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(country), ref = "2"), data = dat)

# Draw a forest plot, keep ylim = c(-2.5, 11) to leave blank space at the bottom
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 11), 
       at = log(c(0.1,1,3,6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 9.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 10.5, c("All others", "Married"))
text(-14, 9.5, "Dataset", pos = 4)


# ==========================================
# Extract the between-group difference results of the Moderator model and keep the required decimal places
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}


text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Other subgroup analyses
rma(yi, vi, data = dat, subset = (country == "1"))
rma(yi, vi, data = dat, subset = (country == "2"))

rma(yi, vi, mods = ~factor(country) - 1, data = dat)
print(res_mod)

# ==============================================================================
# 3. Meta-Analysis and Moderator Analysis for "Single" Group
# ==============================================================================
library(metafor)
library(Hmisc)

# Import the dataset for the single group
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/country/single.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios)
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, append = TRUE)

args(rma)
# Fit the random-effects model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

# Convert log-odds to Odds Ratios
exp(c(0.5212, 0.3476, 0.6947))
confint(res)

# ==========================================
# Pre-calculate the Moderator model to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(country), ref = "2"), data = dat)

# Generate forest plot (Add ylim = c(-2.5, 11) to ensure space at the bottom for text)
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 11), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom labels to the plot
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 9.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 10.5, c("All others", "Married"))
text(-14, 9.5, "Dataset", pos = 4)
# Change 17 to 8.5 to align it horizontally with "Dataset" on the left
text(6, 8.5, "OR [95% CI]", pos = 2)

# ==========================================
# Extract the between-group difference results of the Moderator model and keep the required decimal places
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses by country
rma(yi, vi, data = dat, subset = (country == "1"))
rma(yi, vi, data = dat, subset = (country == "2"))

# Moderator analyses to compare countries
rma(yi, vi, mods = ~factor(country) - 1, data = dat)
print(res_mod)

# ==============================================================================
# 4. Meta-Analysis and Moderator Analysis for "Widowed" Group
# ==============================================================================

library(metafor)
library(Hmisc)

# Import the dataset for the widowed group
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/country/widowed.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios)
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, append = TRUE)

args(rma)
# Fit the random-effects model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

# Convert log-odds to Odds Ratios
exp(c(0.4274, 0.1885, 0.6663))
confint(res)

# ==========================================
# Pre-calculate the Moderator model to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(country), ref = "2"), data = dat)

# Generate forest plot (Add ylim = c(-2.5, 11) to ensure space at the bottom for text)
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 11), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom labels to the plot
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 8.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 9.5, c("All others", "Married"))
text(-14, 8.5, "Dataset", pos = 4)
# Change 17 to 8.5 to align it horizontally with "Dataset" on the left
text(6, 8.5, "OR [95% CI]", pos = 2)

# ==========================================
# Extract the between-group difference results of the Moderator model and keep the required decimal places
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses by country
rma(yi, vi, data = dat, subset = (country == "1"))
rma(yi, vi, data = dat, subset = (country == "2"))

# Moderator analyses to compare countries
rma(yi, vi, mods = ~factor(country) - 1, data = dat)
print(res_mod)



# ==============================================================================
# Meta-Analysis and Moderator Analysis for "Unmarried" Group (Education)
# ==============================================================================

library(metafor)
library(Hmisc)

# Import the dataset
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/education/Unmarried.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios)
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
# Fit the random-effects model
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
res

# Convert log-odds to Odds Ratios
exp(c(0.5042, 0.3994, 0.6091))
confint(res)

# ==========================================
# 提前计算 Moderator 模型 (针对 education)，以便提取数据
# ==========================================
# 注意：education有3个水平，ref="1"时，模型会输出 2vs1 和 3vs1 两个比较结果
res_mod = rma(yi, vi, mods = ~ relevel(factor(education), ref = "1"), data = dat)

# Generate forest plot
# 【修改点】：单纯将 ylim 的上限从 27 减小到 26，黑线会再往下移动 1 个单位
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-3.5, 26), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom labels to the plot
op = par(cex = 0.75, font = 2)

# 文字坐标保持不变
text(c(-9.5, -8, -6, -4.5), 25, c("DPN", "Total", "DPN",  "Total")) 
text(c(-8.75, -5.25), 25.5, c("All others", "Married"))               
text(-14, 24.5, "Dataset", pos = 4)                                   


# ==========================================
# 提取 Moderator 模型的组间差异结果 (提取两组比较)
# ==========================================

# --- 第1组比较：Education Level 2 vs 1 (对应模型系数的第2项) ---
est_val2 <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb2   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub2   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val2   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P < 0.001"))
} else {
  p_val2 <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P = ", .(p_val2)))
}

# --- 第2组比较：Education Level 3 vs 1 (对应模型系数的第3项) ---
est_val3 <- formatC(res_mod$b[3], format="f", digits=2)
ci_lb3   <- formatC(res_mod$ci.lb[3], format="f", digits=2)
ci_ub3   <- formatC(res_mod$ci.ub[3], format="f", digits=2)
z_val3   <- formatC(res_mod$zval[3], format="f", digits=3)

if (res_mod$pval[3] < 0.001) {
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P < 0.001"))
} else {
  p_val3 <- formatC(res_mod$pval[3], format="f", digits=3)
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P = ", .(p_val3)))
}

# ==========================================
# 添加统计结果文字：分两行显示
# ==========================================
text(-14, -1.5, stats_text2, pos = 4, font = 2, cex = 0.95, col = "black")
text(-14, -2.5, stats_text3, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses by education
rma(yi, vi, data = dat, subset = (education == "1"))
rma(yi, vi, data = dat, subset = (education == "2"))
rma(yi, vi, data = dat, subset = (education == "3"))

# Moderator analyses to compare education levels
rma(yi, vi, mods = ~factor(education) - 1, data = dat)

# 打印 Moderator 模型结果供参考
print(res_mod)




# ==============================================================================
# Meta-Analysis and Moderator Analysis for "divorced" Group
# ==============================================================================

library(metafor)
library(Hmisc)

# 1. 导入数据
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/education/divorced.sav")
print(mydata, row.names=FALSE)

# 2. 计算效应量 (Log Odds Ratios)
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
# 3. 拟合随机效应模型
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.6079, 0.4386, 0.7771))
confint(res)

# ==========================================
# 4. 提前计算 Moderator 模型 (针对 group)，以便提取数据
# ==========================================
# 注意：这里将调节变量改为 group
res_mod = rma(yi, vi, mods = ~ relevel(factor(group), ref = "1"), data = dat)

# ==========================================
# 5. 生成森林图
# ==========================================
# 加入 ylim = c(-3.5, 19)，向下扩展底部空间以放置统计文本，顶部黑线定在 19
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-3.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# 添加自定义表头标签
op = par(cex = 0.75, font = 2)

text(c(-9.5, -8, -6, -4.5), 17, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18, c("All others", "Married"))
text(-14, 17, "Dataset", pos = 4)
text(6, 17, "OR [95% CI]", pos = 2)

# ==========================================
# 6. 提取 Moderator 模型的组间差异结果 (提取两组比较)
# ==========================================

# --- 第1组比较：Group Level 2 vs 1 (对应模型系数的第2项) ---
est_val2 <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb2   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub2   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val2   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P < 0.001"))
} else {
  p_val2 <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P = ", .(p_val2)))
}

# --- 第2组比较：Group Level 3 vs 1 (对应模型系数的第3项) ---
est_val3 <- formatC(res_mod$b[3], format="f", digits=2)
ci_lb3   <- formatC(res_mod$ci.lb[3], format="f", digits=2)
ci_ub3   <- formatC(res_mod$ci.ub[3], format="f", digits=2)
z_val3   <- formatC(res_mod$zval[3], format="f", digits=3)

if (res_mod$pval[3] < 0.001) {
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P < 0.001"))
} else {
  p_val3 <- formatC(res_mod$pval[3], format="f", digits=3)
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P = ", .(p_val3)))
}

# ==========================================
# 7. 在底部添加统计结果文字：分两行显示
# ==========================================
text(-14, -1.5, stats_text2, pos = 4, font = 2, cex = 0.95, col = "black")
text(-14, -2.5, stats_text3, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# ==========================================
# 8. 亚组分析及 Moderator 检验输出
# ==========================================
rma(yi, vi, data = dat, subset = (group == "1"))
rma(yi, vi, data = dat, subset = (group == "2"))
rma(yi, vi, data = dat, subset = (group == "3"))

# 比较不同组别的 Moderator 分析
rma(yi, vi, mods = ~factor(group) - 1, data = dat)

# 打印提取使用的 Moderator 模型结果供参考
print(res_mod)



# ==============================================================================
# Meta-Analysis and Moderator Analysis for "widowed" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/education/widowed.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.4001, 0.2571, 0.5432))
confint(res)

# 提前计算 Moderator 模型 (针对 group)，以便提取数据
res_mod = rma(yi, vi, mods = ~ relevel(factor(group), ref = "1"), data = dat)

# 生成森林图，加入 ylim = c(-3.5, 19)
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-3.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18, c("All others", "Married"))
text(-14, 17, "Dataset", pos = 4)
text(6, 17, "OR [95% CI]", pos = 2)

# 提取 Moderator 模型的组间差异结果
# 第1组比较：Group Level 2 vs 1
est_val2 <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb2   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub2   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val2   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P < 0.001"))
} else {
  p_val2 <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P = ", .(p_val2)))
}

# 第2组比较：Group Level 3 vs 1
est_val3 <- formatC(res_mod$b[3], format="f", digits=2)
ci_lb3   <- formatC(res_mod$ci.lb[3], format="f", digits=2)
ci_ub3   <- formatC(res_mod$ci.ub[3], format="f", digits=2)
z_val3   <- formatC(res_mod$zval[3], format="f", digits=3)

if (res_mod$pval[3] < 0.001) {
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P < 0.001"))
} else {
  p_val3 <- formatC(res_mod$pval[3], format="f", digits=3)
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P = ", .(p_val3)))
}

# 在底部添加统计结果文字
text(-14, -1.5, stats_text2, pos = 4, font = 2, cex = 0.95, col = "black")
text(-14, -2.5, stats_text3, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

rma(yi, vi, data = dat, subset = (group == "1"))
rma(yi, vi, data = dat, subset = (group == "2"))
rma(yi, vi, data = dat, subset = (group == "3"))
rma(yi, vi, mods = ~factor(group) - 1, data = dat)
print(res_mod)


# ==============================================================================
# Meta-Analysis and Moderator Analysis for "single1" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/education/single1.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.4369, 0.3334, 0.5405))
confint(res)

# 提前计算 Moderator 模型 (针对 group)，以便提取数据
res_mod = rma(yi, vi, mods = ~ relevel(factor(group), ref = "1"), data = dat)

# 生成森林图，加入 ylim = c(-3.5, 19)
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-3.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18, c("All others", "Married"))
text(-14, 17, "Dataset", pos = 4)
text(6, 17, "OR [95% CI]", pos = 2)

# 提取 Moderator 模型的组间差异结果
# 第1组比较：Group Level 2 vs 1
est_val2 <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb2   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub2   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val2   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P < 0.001"))
} else {
  p_val2 <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text2 <- bquote(paste("Moderator Test (Level 2 vs 1): ", beta, " = ", .(est_val2), 
                              ", 95% CI [", .(ci_lb2), ", ", .(ci_ub2), "]", 
                              ", Z = ", .(z_val2), ", P = ", .(p_val2)))
}

# 第2组比较：Group Level 3 vs 1
est_val3 <- formatC(res_mod$b[3], format="f", digits=2)
ci_lb3   <- formatC(res_mod$ci.lb[3], format="f", digits=2)
ci_ub3   <- formatC(res_mod$ci.ub[3], format="f", digits=2)
z_val3   <- formatC(res_mod$zval[3], format="f", digits=3)

if (res_mod$pval[3] < 0.001) {
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P < 0.001"))
} else {
  p_val3 <- formatC(res_mod$pval[3], format="f", digits=3)
  stats_text3 <- bquote(paste("Moderator Test (Level 3 vs 1): ", beta, " = ", .(est_val3), 
                              ", 95% CI [", .(ci_lb3), ", ", .(ci_ub3), "]", 
                              ", Z = ", .(z_val3), ", P = ", .(p_val3)))
}

# 在底部添加统计结果文字
text(-14, -1.5, stats_text2, pos = 4, font = 2, cex = 0.95, col = "black")
text(-14, -2.5, stats_text3, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

rma(yi, vi, data = dat, subset = (group == "1"))
rma(yi, vi, data = dat, subset = (group == "2"))
rma(yi, vi, data = dat, subset = (group == "3"))
rma(yi, vi, mods = ~factor(group) - 1, data = dat)
print(res_mod)



# ==============================================================================
# Meta-Analysis and Moderator Analysis for "Unmarried" Group
# ==============================================================================

library(metafor)
library(Hmisc)

# Note: Backslashes in the file path have been replaced with forward slashes to avoid R escape errors
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/age/Unmarried.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.5069, 0.3717, 0.6420))
confint(res)

# Pre-calculate the Moderator model (for age), setting the reference group to "2"
res_mod = rma(yi, vi, mods = ~ relevel(factor(age), ref = "2"), data = dat)

# Generate forest plot, adding ylim = c(-2.5, 19) to leave space at the bottom
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18.5, c("All others", "Married"))
text(-14, 17.5, "Dataset", pos = 4)


# Extract group difference results from the Moderator model (Level 1 vs 2)
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P < 0.001"))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P = ", .(p_val)))
}

# Add statistical results text at the bottom
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analysis and moderator effect analysis (using age)
rma(yi, vi, data = dat, subset = (age == "1"))
rma(yi, vi, data = dat, subset = (age == "2"))
rma(yi, vi, mods = ~factor(age) - 1, data = dat)
print(res_mod)



# ==============================================================================
# Meta-Analysis and Moderator Analysis for "single" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/age/single.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.4190, 0.2913, 0.5467))
confint(res)

# Pre-calculate the Moderator model (for age), setting the reference group to "2"
res_mod = rma(yi, vi, mods = ~ relevel(factor(age), ref = "2"), data = dat)

# Generate forest plot, adding ylim = c(-2.5, 19)
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18.5, c("All others", "Married"))
text(-14, 17.5, "Dataset", pos = 4)


# Extract group difference results from the Moderator model (Level 1 vs 2)
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P < 0.001"))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P = ", .(p_val)))
}

# Add statistical results text at the bottom
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analysis and moderator effect analysis (using age)
rma(yi, vi, data = dat, subset = (age == "1"))
rma(yi, vi, data = dat, subset = (age == "2"))
rma(yi, vi, mods = ~factor(age) - 1, data = dat)
print(res_mod)


# ==============================================================================
# Meta-Analysis and Moderator Analysis for "divorced" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/age/divorced.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.5670, 0.3939, 0.7400))
confint(res)

# Pre-calculate the Moderator model (for age), setting the reference group to "2"
res_mod = rma(yi, vi, mods = ~ relevel(factor(age), ref = "2"), data = dat)

# Generate forest plot, adding ylim = c(-2.5, 19)
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18.5, c("All others", "Married"))
text(-14, 17.5, "Dataset", pos = 4)


# Extract group difference results from the Moderator model (Level 1 vs 2)
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P < 0.001"))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P = ", .(p_val)))
}

# Add statistical results text at the bottom
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analysis and moderator effect analysis (using age)
rma(yi, vi, data = dat, subset = (age == "1"))
rma(yi, vi, data = dat, subset = (age == "2"))
rma(yi, vi, mods = ~factor(age) - 1, data = dat)
print(res_mod)



# ==============================================================================
# Meta-Analysis and Moderator Analysis for "widowed" Group
# ==============================================================================

library(metafor)
library(Hmisc)

mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/age/widowed.sav")
print(mydata, row.names=FALSE)

dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

args(rma)
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res)

exp(c(0.5664, 0.3494, 0.78355))
confint(res)

# Pre-calculate the Moderator model (for age), setting the reference group to "2"
res_mod = rma(yi, vi, mods = ~ relevel(factor(age), ref = "2"), data = dat)

# Generate forest plot, adding ylim = c(-2.5, 19)
forest(res, slab = paste(dat$Survey,  sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 19), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 17.5, c("DPN", "Total", "DPN",  "Total"))
text(c(-8.75, -5.25), 18.5, c("All others", "Married"))
text(-14, 17.5, "Dataset", pos = 4)


# Extract group difference results from the Moderator model (Level 1 vs 2)
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

if (res_mod$pval[2] < 0.001) {
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P < 0.001"))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test (Level 1 vs 2): ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), ", P = ", .(p_val)))
}

# Add statistical results text at the bottom
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analysis and moderator effect analysis (using age)
rma(yi, vi, data = dat, subset = (age == "1"))
rma(yi, vi, data = dat, subset = (age == "2"))
rma(yi, vi, mods = ~factor(age) - 1, data = dat)
print(res_mod)



# ==============================================================================
# 1. Meta-Analysis and Moderator Analysis for "Unmarried" Group
# ==============================================================================

# Load necessary libraries
library(metafor) # For conducting meta-analyses and generating forest plots
library(Hmisc)   # For importing SPSS data files (.sav)

# Import the dataset
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/sex/Unmarried.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios) and sampling variances
# measure="OR" specifies Odds Ratio; append=TRUE adds the calculated yi and vi to the dataset
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

# Display arguments for the rma function (optional, for reference)
args(rma)

# Fit a random-effects meta-analysis model using the raw event counts
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res) # Print the overall meta-analysis results

# Exponentiate the log-odds estimate and its confidence intervals to get standard Odds Ratios
# (Note: These values are manually extracted from the 'res' output)
exp(c(0.4983, 0.3642, 0.6325))

# Calculate confidence intervals for the model parameters
confint(res)

# ==========================================
# Pre-calculate the Moderator model (for sex) to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(sex), ref = "2"), data = dat)

# Generate a forest plot to visualize the results
# Add ylim = c(-2.5, 20) to ensure space at the bottom for text, while keeping the top header within bounds
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 20), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom text labels to the forest plot headers
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 18.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 19.5, c("All others", "Married"))
text(-14, 18.5, "Dataset", pos = 4)


# ==========================================
# Extract between-group difference results from the Moderator model and format decimal places as required
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses: Run the meta-analysis separately for each sex
rma(yi, vi, data = dat, subset = (sex == "1")) # Subgroup for sex 1 (e.g., male)
rma(yi, vi, data = dat, subset = (sex == "2")) # Subgroup for sex 2 (e.g., female)

# Moderator analysis (Meta-regression): 
# Model without an intercept (-1) to get the pooled estimate for each sex separately
rma(yi, vi, mods = ~factor(sex) - 1, data = dat)

# Print the Moderator model results for reference
print(res_mod)


# ==============================================================================
# 2. Meta-Analysis and Moderator Analysis for "Single" Group
# ==============================================================================

# Load necessary libraries
library(metafor) # For conducting meta-analyses and generating forest plots
library(Hmisc)   # For importing SPSS data files (.sav)

# Import the dataset
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/sex/single.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios) and sampling variances
# measure="OR" specifies Odds Ratio; append=TRUE adds the calculated yi and vi to the dataset
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

# Display arguments for the rma function (optional, for reference)
args(rma)

# Fit a random-effects meta-analysis model using the raw event counts
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res) # Print the overall meta-analysis results

# Exponentiate the log-odds estimate and its confidence intervals to get standard Odds Ratios
# (Note: These values are manually extracted from the 'res' output)
exp(c(0.4995, 0.3037, 0.6953))

# Calculate confidence intervals for the model parameters
confint(res)

# ==========================================
# Pre-calculate the Moderator model (for sex) to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(sex), ref = "2"), data = dat)

# Generate a forest plot to visualize the results
# Add ylim = c(-2.5, 20) to ensure space at the bottom for text, while keeping the top header within bounds
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 20), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom text labels to the forest plot headers
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 18.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 19.5, c("All others", "Married"))
text(-14, 18.5, "Dataset", pos = 4)

# ==========================================
# Extract between-group difference results from the Moderator model and format decimal places as required
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses: Run the meta-analysis separately for each sex
rma(yi, vi, data = dat, subset = (sex == "1")) # Subgroup for sex 1 (e.g., male)
rma(yi, vi, data = dat, subset = (sex == "2")) # Subgroup for sex 2 (e.g., female)

# Moderator analysis (Meta-regression): 
# Model without an intercept (-1) to get the pooled estimate for each sex separately
rma(yi, vi, mods = ~factor(sex) - 1, data = dat)

# Print the Moderator model results for reference
print(res_mod)

# ==============================================================================
# 3. Meta-Analysis and Moderator Analysis for "Divorced" Group
# ==============================================================================

# Load necessary libraries
library(metafor) # For conducting meta-analyses and generating forest plots
library(Hmisc)   # For importing SPSS data files (.sav)

# Import the dataset
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/sex/divorced.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios) and sampling variances
# measure="OR" specifies Odds Ratio; append=TRUE adds the calculated yi and vi to the dataset
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

# Display arguments for the rma function (optional, for reference)
args(rma)

# Fit a random-effects meta-analysis model using the raw event counts
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res) # Print the overall meta-analysis results

# Exponentiate the log-odds estimate and its confidence intervals to get standard Odds Ratios
# (Note: These values are manually extracted from the 'res' output)
exp(c(0.5597, 0.3750, 0.7445))

# Calculate confidence intervals for the model parameters
confint(res)

# ==========================================
# Pre-calculate the Moderator model (for sex) to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(sex), ref = "2"), data = dat)

# Generate a forest plot to visualize the results
# Add ylim = c(-2.5, 20) to ensure space at the bottom for text, while keeping the top header within bounds
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 20), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom text labels to the forest plot headers
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 18.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 19.5, c("All others", "Married"))
text(-14, 18.5, "Dataset", pos = 4)

# ==========================================
# Extract between-group difference results from the Moderator model and format decimal places as required
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses: Run the meta-analysis separately for each sex
rma(yi, vi, data = dat, subset = (sex == "1")) # Subgroup for sex 1 (e.g., male)
rma(yi, vi, data = dat, subset = (sex == "2")) # Subgroup for sex 2 (e.g., female)

# Moderator analysis (Meta-regression): 
# Model without an intercept (-1) to get the pooled estimate for each sex separately
rma(yi, vi, mods = ~factor(sex) - 1, data = dat)

# Print the Moderator model results for reference
print(res_mod)


# ==============================================================================
# 4. Meta-Analysis and Moderator Analysis for "Widowed" Group
# ==============================================================================

# Load necessary libraries
library(metafor) # For conducting meta-analyses and generating forest plots
library(Hmisc)   # For importing SPSS data files (.sav)

# Import the dataset
mydata = spss.get("E:/NHB/SAS and R software code/③Moderator Analyses/sex/widowed.sav")
print(mydata, row.names=FALSE)

# Calculate effect sizes (Log Odds Ratios) and sampling variances
# measure="OR" specifies Odds Ratio; append=TRUE adds the calculated yi and vi to the dataset
dat = escalc(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata,
             append = TRUE)

# Display arguments for the rma function (optional, for reference)
args(rma)

# Fit a random-effects meta-analysis model using the raw event counts
res = rma(ai = tpos, bi = tneg, ci = cpos, di = cneg, data = mydata, measure = "OR")
print(res) # Print the overall meta-analysis results

# Exponentiate the log-odds estimate and its confidence intervals to get standard Odds Ratios
# (Note: These values are manually extracted from the 'res' output)
exp(c(0.3316, 0.1893, 0.4739))

# Calculate confidence intervals for the model parameters
confint(res)

# ==========================================
# Pre-calculate the Moderator model (for sex) to extract data
# ==========================================
res_mod = rma(yi, vi, mods = ~ relevel(factor(sex), ref = "2"), data = dat)

# Generate a forest plot to visualize the results
# Add ylim = c(-2.5, 20) to ensure space at the bottom for text, while keeping the top header within bounds
forest(res, slab = paste(dat$Survey, sep = ", "),
       xlim = c(-14, 7), 
       ylim = c(-2.5, 20), 
       at = log(c(0.1, 1, 3, 6)), atransf = exp,
       ilab = cbind(dat$tpos, dat$tneg, dat$cpos, dat$cneg),
       ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75)

# Add custom text labels to the forest plot headers
op = par(cex = 0.75, font = 2)
text(c(-9.5, -8, -6, -4.5), 18.5, c("DPN", "Total", "DPN", "Total"))
text(c(-8.75, -5.25), 19.5, c("All others", "Married"))
text(-14, 18.5, "Dataset", pos = 4)

# ==========================================
# Extract between-group difference results from the Moderator model and format decimal places as required
# ==========================================
# Keep 2 decimal places for β and 95% CI
est_val <- formatC(res_mod$b[2], format="f", digits=2)
ci_lb   <- formatC(res_mod$ci.lb[2], format="f", digits=2)
ci_ub   <- formatC(res_mod$ci.ub[2], format="f", digits=2)

# Keep 3 decimal places for Z value
z_val   <- formatC(res_mod$zval[2], format="f", digits=3)

# Keep 3 decimal places for P value, and handle the case where P < 0.001
if (res_mod$pval[2] < 0.001) {
  p_text <- "< 0.001"
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P ", .(p_text)))
} else {
  p_val <- formatC(res_mod$pval[2], format="f", digits=3)
  stats_text <- bquote(paste("Moderator Test: ", beta, " = ", .(est_val), 
                             ", 95% CI [", .(ci_lb), ", ", .(ci_ub), "]", 
                             ", Z = ", .(z_val), 
                             ", P = ", .(p_val)))
}

# ==========================================
# Add statistical result text: font = 2 (bold), cex = 0.95 (moderate size), col = "black" (solid black)
# ==========================================
text(-14, -1.5, stats_text, pos = 4, font = 2, cex = 0.95, col = "black")

par(op)

# Subgroup analyses: Run the meta-analysis separately for each sex
rma(yi, vi, data = dat, subset = (sex == "1")) # Subgroup for sex 1 (e.g., male)
rma(yi, vi, data = dat, subset = (sex == "2")) # Subgroup for sex 2 (e.g., female)

# Moderator analysis (Meta-regression): 
# Model without an intercept (-1) to get the pooled estimate for each sex separately
rma(yi, vi, mods = ~factor(sex) - 1, data = dat)

# Print the Moderator model results for reference
print(res_mod)
