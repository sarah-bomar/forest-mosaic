# Brown Statistics
# Libraries ----
library(tidyverse)
library(car)
library(e1071)
library(ggsignif)

# Load Data ----
setwd("Field Data/Brown Transects")
quad <- read.csv("Brown_byQuadrat.csv")

quad$load_small <- rowSums(subset(quad, select = c("hr1", "hr10", "hr100")))
quad$load_large <- rowSums(subset(quad, select = c("R_3", "S_3")))
quad$load_total <- rowSums(subset(quad, select = c("hr1", "hr10", "hr100", "R_3", "S_3")))
quad$Treatment <- ifelse(grepl("B", quad$Subsite), "Burned", "Unburned")
quad$Subsite <- paste0(quad$Site,"-",quad$Subsite)

# Test Transformations ----
## 1hr (Square Root Transform) ----
count <- quad %>%
  filter(hr1 > 0) %>%
  nrow()
count #124

hist(quad$hr1, breaks = 10, main = "Hist 1hr") #right-skewed
skewness(quad$hr1) #2.434987
skewness(log1p(quad$hr1)) #-2.92965
skewness(1/(quad$hr1+1)) # 10.89516
skewness(sqrt(quad$hr1)) # 0.6424278 
hist(sqrt(quad$hr1), breaks = 10, main = "Hist Sqrt(1hr)")

## 10hr (Square Root Transform) ----
count <- quad %>%
  filter(hr10 > 0) %>%
  nrow()
count #113

hist(quad$hr10, breaks = 10, main = "Hist 10hr") #right-skewed
skewness(quad$hr10) #1.026786 (close)
skewness(log1p(quad$hr10)) #-2.322661
skewness(1/(quad$hr10+1)) # 2.709926
skewness(sqrt(quad$hr10)) # -0.2860735
hist(sqrt(quad$hr10), breaks = 10, main = "Hist Sqrt(10hr)")

## 100hr (Reciprocal Transform) ----
count <- quad %>%
  filter(hr100 > 0) %>%
  nrow()
count #158

hist(quad$hr100, breaks = 10, main = "Hist 100hr") #heavily right-skewed
skewness(quad$hr100) #2.049587
skewness(log1p(quad$hr100)) #0.1608552
skewness(1/(quad$hr100+1)) # -0.1426457
skewness(sqrt(quad$hr100)) # 0.5680824
hist(1/(quad$hr100+1), breaks = 10, main = "Hist 1/(100hr+1)")
hist(log1p(quad$hr100))


## 3+Rotten (None but Reciprocal worked best) ----
count <- quad %>%
  filter(R_3 > 0) %>%
  nrow()
count #31

hist(quad$R_3, breaks = 10, main = "Hist 3+ Rotten") #heavily right-skewed
skewness(quad$R_3) #3.741911
skewness(log1p(quad$R_3)) #1.290261
skewness(1/(quad$R_3+1)) #-1.153701
skewness(sqrt(quad$R_3)) #1.897671
hist(1/(quad$R_3+1), breaks = 10, main = "Hist 1/(R_3+1)")

## 3+Sound (None but Reciprocal worked best) ----
count <- quad %>%
  filter(S_3 > 0) %>%
  nrow()
count #18

hist(quad$S_3, breaks = 10, main = "Hist 3+ Sound") #heavily right-skewed
skewness(quad$S_3) #5.666998
skewness(log1p(quad$S_3)) #2.102502
skewness(1/(quad$S_3+1)) #-2.004077
skewness(sqrt(quad$S_3)) #2.761104
hist(1/(quad$S_3+1), breaks = 10, main = "Hist Recip. (S_3+1)")

## Small Load (Square Root Transform) ----
count <- quad %>%
  filter(load_small > 0) %>%
  nrow()
count #125

hist(quad$load_small, breaks = 10, main = "Hist 1 hr, 10 hr, 100hr") #right-skewed
skewness(quad$load_small) #1.320925
skewness(log1p(quad$load_small)) #-1.198136
skewness(1/(quad$load_small+1)) #4.857496
skewness(sqrt(quad$load_small)) #0.1972949
hist(sqrt(quad$load_small), breaks = 10, main = "Hist Sqrt 1 hr, 10 hr, 100hr")

## Large Load (Reciprocal Transform) ----
count <- quad %>%
  filter(load_large > 0) %>%
  nrow()
count #43

hist(quad$load_large, breaks = 10, main = "Hist 3+ Sound & Rotten") #heavily right-skewed
skewness(quad$load_large) #3.484423
skewness(log1p(quad$load_large)) #0.7732143
skewness(1/(quad$load_large+1)) #-0.6494282
skewness(sqrt(quad$load_large)) #1.414013
hist(1/(quad$load_large+1), breaks = 10, main = "Hist Recip. 3+ Sound & Rotten")

## Total Load (Square Root Transform) ----
count <- quad %>%
  filter(load_total > 0) %>%
  nrow()
count #125

hist(quad$load_total, breaks = 10, main = "Hist Total Load")
skewness(quad$load_total) #1.298998
skewness(log1p(quad$load_total)) #-1.191838
skewness(1/(quad$load_total+1)) #5.095885
skewness(sqrt(quad$load_total)) #0.1925347
hist(sqrt(quad$load_total), breaks = 10, main = "Hist Sqrt Total Load")

## Fuel Depth (Duff + Litter) (Log Transform) ----
count <- quad %>%
  filter(duff_av_cm > 0) %>%
  nrow()
count #113

hist(quad$duff_av_cm, breaks = 10, main = "Hist Fuel Depth") #heavily right-skewed
skewness(quad$duff_av_cm) #5.744366
skewness(log1p(quad$duff_av_cm)) #0.7159058
skewness(1/(quad$duff_av_cm +1)) #0.9838668
skewness(sqrt(quad$duff_av_cm)) #1.641614
hist(log1p(quad$duff_av_cm), breaks = 10, main = "Hist log1p Fuel Depth")

## Fuel Height (Log Transform) ----
## Large
count <- quad %>%
  filter(fuel_av_cm > 0) %>%
  nrow()
count #125

hist(quad$fuel_av_cm, breaks = 10, main = "Hist Fuel Height") #right-skewed
skewness(quad$fuel_av_cm) #2.066639
skewness(log1p(quad$fuel_av_cm)) #0.04136847
skewness(1/(quad$fuel_av_cm +1)) #1.878194
skewness(sqrt(quad$fuel_av_cm)) #0.9764113
hist(log1p(quad$fuel_av_cm), breaks = 10, main = "Hist log1p Fuel Height")

# Final Transformations ----
hr1_trans <- sqrt(quad$hr1)
hr10_trans <- sqrt(quad$hr10)
hr100_trans <- 1/(quad$hr100+1)
R_3_trans <- 1/(quad$R_3+1)
S_3_trans <- 1/(quad$S_3+1)
load_small_trans <- sqrt(quad$load_small)
load_large_trans <- 1/(quad$load_large+1)
load_total_trans <- sqrt(quad$load_total)
duff_trans <- log1p(quad$duff_av_cm)
fuel_trans <- log1p(quad$fuel_av_cm)

# Boxplots ----
quartz()
par(mfrow = c(1,3))
## Total Load ----
boxplot(load_total_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "Total Load x Trt")
boxplot(load_total_trans ~ Site, data = quad, main = "Total Load x Site")
boxplot(load_total_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "Small Load x Trt & Site")

## Small Load ----
boxplot(load_small_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "Small Load x Trt")
boxplot(load_small_trans ~ Site, data = quad, main = "Small Load x Site")
boxplot(load_small_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "Small Load x Trt & Site")

## Large Load ----
boxplot(load_large_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "Large Load x Trt")
boxplot(load_large_trans ~ Site, data = quad, main = "Large Load x Site")
boxplot(load_large_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "Large Load x Trt & Site")

## 1 hr ----
boxplot(hr1_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "1 hr x Trt")
boxplot(hr1_trans ~ Site, data = quad, main = "1 hr x Site")
boxplot(hr1_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "1 hr x Trt & Site")

## 10 hr ----
boxplot(hr10_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "10 hr x Trt")
boxplot(hr10_trans ~ Site, data = quad, main = "10 hr x Site")
boxplot(hr10_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "10 hr x Trt & Site")

## 100 hr ----
boxplot(hr100_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "100 hr x Trt")
boxplot(hr100_trans ~ Site, data = quad, main = "100 hr x Site")
boxplot(hr100_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "100 hr x Trt & Site")

## Fuel Depth ----
boxplot(duff_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "Duff x Trt")
boxplot(duff_trans ~ Site, data = quad, main = "Duff x Site")
boxplot(duff_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "Duff x Trt & Site")

## Fuel Height ----
boxplot(fuel_trans ~ Treatment, data = quad, col = c("tomato1", "goldenrod1"), main = "Fuel x Trt")
boxplot(fuel_trans ~ Site, data = quad, main = "Fuel x Site")
boxplot(fuel_trans ~ Treatment * Site, data = quad, col = c("tomato1", "goldenrod1"), main = "Fuel x Trt & Site")

dev.off()

# Subsite Boxplots ----
pdf(file = "Subsite Boxplots/Subsite_Boxplots.pdf")
boxplot(load_total ~ Subsite, data = quad, main = "Total Load")
boxplot(load_small ~ Subsite, data = quad, main = "Small Load")
boxplot(load_large ~ Subsite, data = quad, main = "Large Load")
boxplot(hr1 ~ Subsite, data = quad, main = "1hr Load")
boxplot(hr10 ~ Subsite, data = quad, main = "10hr Load")
boxplot(hr100 ~ Subsite, data = quad, main = "100hr Load")
boxplot(duff_av_cm ~ Subsite, data = quad, main = "Fuel Depth")
boxplot(fuel_av_cm ~ Subsite, data = quad, main = "Fuel Height")

boxplot(load_total_trans ~ Subsite, data = quad, main = "Total Load Transformed")
boxplot(load_small_trans ~ Subsite, data = quad, main = "Small Load Transformed")
boxplot(load_large_trans ~ Subsite, data = quad, main = "Large Load Transformed")
boxplot(hr1_trans ~ Subsite, data = quad, main = "1hr Load Transformed")
boxplot(hr10_trans ~ Subsite, data = quad, main = "10hr Load Transformed")
boxplot(hr100_trans ~ Subsite, data = quad, main = "100hr Load Transformed")
boxplot(duff_trans ~ Subsite, data = quad, main = "Duff Transformed")
boxplot(fuel_trans ~ Subsite, data = quad, main = "Fuel Transformed")
dev.off()
# Power ----
burned <- subset(quad, Treatment == "Burned")
unburned <- subset(quad, Treatment == "Unburned")
abs(mean(burned$load_total) - mean(unburned$load_total))
sd(quad$load_total)

# Load total
power.t.test(power = 0.95, delta = 1635.377, sd = 4659.556, type = "two.sample") # n = 212 no power
power.t.test(power = 0.95, delta = 1635.377, sd = 4659.556, type = "one.sample") # n = 108 power
power.t.test(power = 0.95, delta = 1635.377, sd = 4659.556, type = "paired") # n = 108 power



# Models ----
## By Treatment ----
### Load Total (SIG)
mod <- aov(load_total_trans ~ Treatment, data = quad)
qqPlot(mod) # Looks good
Anova(mod) #Pr = 0.049; should be fine for this data (normal and large sample size)
wilcox.test(load_total_trans ~ Treatment, data = quad) # W = 2277.5, p-value = 0.1061

### Small Load (SIG)
mod <- aov(load_small_trans ~ Treatment, data = quad)
qqPlot(mod) # Looks good
Anova(mod) #Pr = 0.044; should be fine for this data (normal and large sample size)
wilcox.test(load_small_trans ~ Treatment, data = quad) # W = 2279.5, p-value = 0.104

### Large Load (HOW TO APPROACH THIS??) (NOT SIG)
mod <- aov(load_large_trans ~ Treatment, data = quad)
qqPlot(mod) # Not gonna work
wilcox.test(load_large_trans ~ Treatment, data = quad) # W = 1927, p-value = 0.8956

## 1 hr (NOT SIG)
mod <- aov(hr1_trans ~ Treatment, data = quad)
qqPlot(mod) # Looks relatively good
Anova(mod) #Pr = 0.105
wilcox.test(hr1_trans ~ Treatment, data = quad) # W = 1640, p-value = 0.1253

## 10 hr (SIG)
mod <- aov(hr10_trans ~ Treatment, data = quad)
qqPlot(mod) # Looks relatively good (double check with Mark)
Anova(mod) #Pr = 0.01
wilcox.test(hr10_trans ~ Treatment, data = quad) # W = 2437, p-value = 0.01552

## 100 hr (NOT SIG)
mod <- aov(hr100_trans ~ Treatment, data = quad)
qqPlot(mod) # Not Gonna Work
wilcox.test(hr100_trans ~ Treatment, data = quad) # W = 1832, p-value = 0.5236

## Fuel Depth (SIG)
mod <- aov(duff_trans ~ Treatment, data = quad)
qqPlot(mod) # Looks relatively good (double check with Mark)
Anova(mod) #Pr = 4.33 e-15
wilcox.test(duff_trans ~ Treatment, data = quad) # W = 483.5, p-value = 4.19e-13

## Fuel Height (NOT SIG)
mod <- aov(fuel_trans ~ Treatment, data = quad)
qqPlot(mod) # looks good
Anova(mod) #Pr = 0.171
wilcox.test(fuel_trans ~ Treatment, data = quad) # W = 2256.5, p-value = 0.1305

## By Site ----
### Load Total (NOT SIG)
mod <- aov(load_total_trans ~ Site, data = quad)
qqPlot(mod) # Looks good
Anova(mod) #Pr = 0.26; should be fine for this data (normal and large sample size)
kruskal.test(load_total_trans ~ Site, data = quad) # X2 = 2.466, p-value = 0.29

### Small Load (NOT SIG)
mod <- aov(load_small_trans ~ Site, data = quad)
qqPlot(mod) # Looks good
Anova(mod) #Pr = 0.27; should be fine for this data (normal and large sample size)
kruskal.test(load_small_trans ~ Site, data = quad) # X2 = 2.452, p-value = 0.29

### Large Load (SIG)
mod <- aov(load_large_trans ~ Site, data = quad)
qqPlot(mod) # Not gonna work
kruskal.test(load_large_trans ~ Site, data = quad) # X2 = 7.8, p-value = 0.02

## 1 hr (NOT SIG)
mod <- aov(hr1_trans ~ Site, data = quad)
qqPlot(mod) # Looks relatively good
Anova(mod) #Pr = 0.80; should be fine for this data (normal and large sample size)
kruskal.test(hr1_trans ~ Site, data = quad) # X2 = 1.15, p-value = 0.56

## 10 hr (NOT SIG)
mod <- aov(hr10_trans ~ Site, data = quad)
qqPlot(mod) # Looks relatively good
Anova(mod) #Pr = 0.42; should be fine for this data (normal and large sample size)
kruskal.test(hr10_trans ~ Site, data = quad) # X2 = 0.78, p-value = 0.68

## 100 hr (NOT SIG)
mod <- aov(hr100_trans ~ Site, data = quad)
qqPlot(mod) # Not gonna work
kruskal.test(hr100_trans ~ Site, data = quad) # X2 = 2.02, p-value = 0.36

## Fuel Depth (NOT SIG)
mod <- aov(duff_trans ~ Site, data = quad)
qqPlot(mod) # Looks relatively good (double check with Mark)
Anova(mod) #Pr = 0.35
kruskal.test(duff_trans ~ Site, data = quad) # X2 = 2.99, p-value = 0.224

## Fuel Height (NOT SIG)
mod <- aov(fuel_trans ~ Site, data = quad)
qqPlot(mod) # looks good
Anova(mod) #Pr = 0.49
kruskal.test(fuel_trans ~ Site, data = quad) # X2 = 1.78, p-value = 0.41

# SHCP B1 v. B2 ----
SHCP_b <- subset(quad, Site == "SHCP" & Treatment == "Burned")
SHCP_b1 <- subset(quad, Subsite == "SHCP-B1")
SHCP_b2 <- subset(quad, Subsite == "SHCP-B2")

d <- abs(mean(SHCP_b1$load_total)-mean(SHCP_b2$load_total))
sd <- sd(SHCP_b$load_total)
power.t.test(n = nrow(SHCP_b)/2, delta = d, sd = sd)
power.t.test(delta = d, power = 0.95, sd = sd, type = "paired") # n = 2088
t.test(SHCP_b1$load_total, SHCP_b2$load_total, paired = T) # p = 0.16; total load not sig

d <- abs(mean(SHCP_b1$load_small)-mean(SHCP_b2$load_small))
power.t.test(delta = d, power = 0.95, type = "paired") # n = 2
t.test(SHCP_b1$load_small, SHCP_b2$load_small, paired = T) # p = 0.15; small load not sig

d <- abs(mean(SHCP_b1$load_large)-mean(SHCP_b2$load_large))
power.t.test(delta = d, power = 0.95, type = "paired") # n = 2
t.test(SHCP_b1$load_large, SHCP_b2$load_large, paired = T) # p = 0.14; large load not sig

d <- abs(mean(SHCP_b1$hr1)-mean(SHCP_b2$hr1))
power.t.test(delta = d, power = 0.95, type = "paired") # n = 2
t.test(SHCP_b1$hr1, SHCP_b2$hr1, paired = T) # p = 1.23e-6; 1 hr sig (B2 higher)

d <- abs(mean(SHCP_b1$hr10)-mean(SHCP_b2$hr10))
power.t.test(delta = d, power = 0.95, type = "paired") # n = 2
t.test(SHCP_b1$hr10, SHCP_b2$hr10, paired = T) #p = 0.02; 10 hr sig (B2 higher)

d <- abs(mean(SHCP_b1$hr100)-mean(SHCP_b2$hr100))
power.t.test(delta = d, power = 0.95, type = "paired") # n = 2
t.test(SHCP_b1$hr100, SHCP_b2$hr100, paired = T) #p = 0.77; 100 hr not sig

t.test(SHCP_b1$duff_av_cm, SHCP_b2$duff_av_cm, paired = T) #p = 0.12; duff not sig

t.test(SHCP_b1$fuel_av_cm, SHCP_b2$fuel_av_cm, paired = T) #p = 0.80; fuel not sig
