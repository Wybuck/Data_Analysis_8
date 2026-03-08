# Wyatt Buckman Data Analysis 8 
# Import library
library(tidyverse)

# Import data of both tire brands 
brand1 <- c(50,54,53,47,61,56,51,51,48,56,53,43,58,52,48)
brand2 <- c(57,61,47,52,53,57,56,53,67,58,62,56,56,62,57)

# Compute both sample means 
mean(brand1)
mean(brand2)

# Compute both sample standard deviations
sd(brand1)
sd(brand2)

# Compute the length of both samples 
length(brand1)
length(brand2)

# Calculate point estimate 
mean(brand1) - mean(brand2)

# Calculate the standard error estimate 
sqrt(sd(brand1)^2/15+sd(brand2)^2/15)

# Confidence Interval (90%) 
(mean(brand1) - mean(brand2)) + c(-1,1) * qt(0.95, 27.944) *sqrt((sd(brand1)^2)/15+(sd(brand2)^2)/15)

# Test Statistic 
(mean(brand1) - mean(brand2))/sqrt(sd(brand1)^2/15+sd(brand2)^2/15)

# P-Value
2*(1-pt(abs((mean(brand1) - mean(brand2))/sqrt(sd(brand1)^2/15+sd(brand2)^2/15)),27.944))

# ANOVA test p-value
1 - pf(2.189, 4, 1167)
