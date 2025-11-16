## IEM 4783 Project - baseball analytics
rm(list=ls())

# ======================= Import 2015-24 Data ===========================
cur = read.csv("C:/Users/eocon/OneDrive/Documents/RScripts/team stats 15-24.csv")
cur = cur[-c(28,29)]  # drop null cols
head(cur)

# define winning percent
cur["wp"] = cur["W"]/(cur["W"] + cur["L"])
head(cur)

# ======================== VIF Reduction ================================
lm.fit = lm(wp ~ .-TeamID-W-L, data=cur)

library(car)
vif(lm.fit)

# remove OPS, pAVG
lm.fit = lm(W ~ .-TeamID-L-OPS-pAVG, data=cur)
vif(lm.fit)
# remove SLG, WHIP
lm.fit = lm(W ~ .-TeamID-L-OPS-pAVG-SLG-WHIP, data=cur)
# remove AVG, H.9
lm.fit = lm(W ~ .-TeamID-L-OPS-pAVG-SLG-WHIP-AVG-H.9, data=cur)
# remove wOBA, FIP
lm.fit = lm(W ~ .-TeamID-L-OPS-pAVG-SLG-WHIP-AVG-H.9-wOBA-FIP, data=cur)
# remove OBP, ERA
lm.fit = lm(W ~ .-TeamID-L-OPS-pAVG-SLG-WHIP-AVG-H.9-wOBA-FIP-OBP-ERA, data=cur)
# with this one, all VIF < 5
lm.fit = lm(wp ~ .-TeamID-W-L-OPS-pAVG-SLG-WHIP-AVG-H.9-wOBA-FIP-OBP-ERA-wRAA, data=cur)
vif(lm.fit)

# ==================== Descriptive Statistics Current ==========================
summary(cur)
var(cur$wRC)

# get mode with DescTools package
install.packages("DescTools")
library(DescTools)
Mode(cur$wRC)

# ==================== Fitting Regression for Current ========================
# fit multiple regression model
lm.fit = lm(wp ~ Age+SB.+BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+wRC+ pBABIP+LOB.+Start.Relief.IP, data=cur)
summary(lm.fit)

# remove insignificant variables
lm.fit1 = lm(wp ~ SB.+BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+pBABIP+LOB.+Start.Relief.IP, data=cur)
summary(lm.fit1)

anova(lm.fit1, lm.fit)  # compare, proceed with lm.fit1

# =================== Assumption Validation for Current =======================
par(mfrow=c(2,2))  # display 2 by 2
plot(lm.fit1)

# remove outliers 171, 207, 40
cur = cur[-207,]
cur = cur[-171,]
cur = cur[-40,]

# refit model
lm.fit1 = lm(wp ~ SB.+BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+pBABIP+LOB.+Start.Relief.IP, data=cur)
plot(lm.fit1)

boxplot(cur$wp)

library(car)
vif(lm.fit1)


# ======================= Import 1995-2004 Data ===========================
old = read.csv("C:/Users/eocon/OneDrive/Documents/RScripts/team stats 95-04.csv")
old = old[-c(28)]  # drop null cols

# define winning percent
old["wp"] = old["W"]/(old["W"] + old["L"])
head(cur)


# ===================== Descriptive Statistics for Old ======================
summary(old)
# mean and variance one at a time
var(old$wRC)
Mode(old$wRC)


# ======================= Fit Regression for Old =========================
# fit multiple regression model
lm.fit2 = lm(wp ~ Age+SB.+BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+wRC+ pBABIP+LOB.+Start.Relief.IP, data=old)
summary(lm.fit2)

# remove insignificant variables
lm.fit3 = lm(wp ~ BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+pBABIP+LOB., data=old)
summary(lm.fit3)

anova(lm.fit3, lm.fit2)

# ==================== Assumption Validation for Old =========================
par(mfrow=c(2,2))  # display 2 by 2
plot(lm.fit3)

old = old[-246,]
old = old[-161,]
old = old[-71,]

# boxplot shows one outlier - 2003 DET. find it and remove
bp = boxplot(old$wp)
bp$out
old = old[-260,]  # 2003 DET
bp = boxplot(old$wp)

# refit model
lm.fit3 = lm(wp ~ BB.+K.+ISO+BABIP+K.9+BB.9+HR.9+pBABIP+LOB., data=old)
plot(lm.fit3)

vif(lm.fit3)

# =================== Final Models ==========================
# for current dataset
summary(lm.fit1)

# for old dataset
summary(lm.fit3)
