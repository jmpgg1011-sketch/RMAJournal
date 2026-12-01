# RMAJournal - Practical 4: Hypothesis Testing and Power Calculation
# Run line by line in RStudio.

# Aim:  Understand hypothesis testing and its role in assessing experiment outcomes by performing hypothesis tests, effect size and power calculations for retail marketing experiments using R.
# a. Formulate the null and alternative hypotheses for a retail marketing experiment.
# b. Conduct an independent-samples t-test in R and interpret the p-value.
# c. Calculate an effect size using Cohen's d.
# d. Calculate statistical power and the sample size required for 80% power.
# e. Apply chi-square tests, two-sample t-tests, ANOVA and power analysis to an A/B test of an e-commerce website.
# f. Interpret statistical results in a retail business context.
# Dataset used:
# 1. Customer spending data – Control (existing promotion) vs Treatment (new promotional campaign), 10 customers each
# 2. Case Study 1: Discount coupon data, and Case Study 2: Personalized advertisement data
# 3. Case Study 2 (Case Study worksheet): A/B Testing for an E-Commerce Website – retail2 dataset (40 customers)
# Part A: Complete R Program – Hypothesis Testing and Power Calculation
# Business Problem: A retail company wants to evaluate whether a new promotional campaign increases the average amount spent by customers.
# • H0: µT = µC – the new promotional campaign does not increase average customer spending.
# • H1: µT > µC – the new promotional campaign increases average customer spending (one-tailed test).
# • Test: Independent-samples t-test, significance level α = 0.05.
# Step 1- Enter the Data
control <- c(520, 480, 510, 495, 530,
             470, 515, 500, 485, 525)
treatment <- c(610, 590, 625, 580, 640,
               570, 605, 615, 600, 630)
control
treatment
# Step 2- Sample Sizes
length(control)
length(treatment)
# Step 3- Means
mean(control)
mean(treatment)
mean(treatment) - mean(control)
# Step 4- Standard Deviations
sd(control)
sd(treatment)
# Step 5- Summary Statistics
summary(control)
summary(treatment)
# Interpretation:  Each group has 10 customers. The control group's mean spending is Rs. 503 (SD = 20.30, range 470–530), and the treatment group's mean is Rs. 606.5 (SD = 22.24, range 570–640).
# Step 6- Create Data Frame
spending <- c(control, treatment)
group <- factor(c(
  rep("Control", length(control)),
  rep("Treatment", length(treatment))
))
data <- data.frame(group, spending)
data
# Step 7- Box Plot
boxplot(
  spending ~ group,
  data = data,
  main = "Customer Spending by Marketing Campaign",
  xlab = "Marketing Group",
  ylab = "Customer Spending (Rs.)"
)
# Interpretation:  The treatment box is completely above the control box and the two do not overlap at all: the lowest treatment value (570) is higher than the highest control value (530).
# Step 8- Independent-Samples t-Test
result <- t.test(
  treatment,
  control,
  alternative = "greater",
  var.equal = TRUE
)
result
# Interpretation:  t = 10.868, df = 18, p-value = 1.222e-09.
# Step 9- Pooled Standard Deviation
n1 <- length(control)
n2 <- length(treatment)
pooled_sd <- sqrt(
  ((n1 - 1) * sd(control)^2 +
   (n2 - 1) * sd(treatment)^2) /
  (n1 + n2 - 2)
)
pooled_sd
# Step 10- Cohen's d
d <- (mean(treatment) - mean(control)) / pooled_sd
d
# Interpretation:  Pooled SD = 21.29 and Cohen's d = 4.86.
# Step 11- Power Calculation
power.t.test(
  n = 10,
  delta = mean(treatment) - mean(control),
  sd = pooled_sd,
  sig.level = 0.05,
  type = "two.sample",
  alternative = "one.sided"
)
# Interpretation:  With n = 10 per group, a difference of 103.5 and SD 21.29, the power is ≈ 1 (100%).
# Step 12- Sample Size for 80% Power
power.t.test(
  delta = mean(treatment) - mean(control),
  sd = pooled_sd,
  power = 0.80,
  sig.level = 0.05,
  type = "two.sample",
  alternative = "one.sided"
)
# Interpretation:  The required sample size is n = 1.81 per group, which is rounded up to 2 customers per group.
# Result Interpretation Table
#   Measure                   | Result
#   --------------------------+-------------------------
#   Control group mean        | Rs. 503.0
#   Treatment group mean      | Rs. 606.5
#   Difference in means       | Rs. 103.5
#   Control SD                | 20.30
#   Treatment SD              | 22.24
#   t-statistic               | 10.868
#   Degrees of freedom        | 18
#   p-value                   | 1.222e-09
#   Significance level        | 0.05
#   Decision                  | Reject H0
#   Cohen's d                 | 4.86 (very large effect)
#   Statistical power         | ≈ 1.00 (100%)
#   Sample size for 80% power | 1.81 → 2 per group
# Final Statistical Conclusion
# At the 5% significance level, the p-value obtained from the independent-samples t-test is 1.222e-09.
# Part B: Exercise Case Studies
# Case Study 1: Effect of a Discount Coupon on Customer Spending
# A retail supermarket wants to evaluate whether providing a Rs. 200 discount coupon increases the average purchase amount. 20 customers are randomly divided into a control group (regular offer) and a treatment group (Rs. 200 discount coupon).
cs1_control <- c(820, 780, 850, 790, 810, 760, 830, 800, 775, 840)
cs1_treatment <- c(940, 910, 980, 900, 950, 870, 960, 920, 890, 970)
mean(cs1_control); sd(cs1_control)
mean(cs1_treatment); sd(cs1_treatment)
# Q. 1. Mean and standard deviation of both groups.
# Ans.  Control group: mean = Rs. 805.5, SD = 29.67.
# Q. 2. State H0 and H1.
# Ans.  H0: µT = µC – the discount coupon does not increase average customer spending.
cs1_result <- t.test(cs1_treatment, cs1_control,
                     alternative = "greater", var.equal = TRUE)
cs1_result
# Q. 3–5. Test statistic, degrees of freedom, p-value, confidence interval and decision.
# Ans.  Test statistic t = 8.282, degrees of freedom = 18, p-value = 7.455e-08, one-sided 95% confidence interval = 97.64 to ∞.
cs1_sp <- sqrt(((10 - 1) * sd(cs1_control)^2 + (10 - 1) * sd(cs1_treatment)^2) / (10 + 10 - 2))
cs1_sp
cs1_d <- (mean(cs1_treatment) - mean(cs1_control)) / cs1_sp
cs1_d
power.t.test(n = 10, delta = mean(cs1_treatment) - mean(cs1_control), sd = cs1_sp,
             sig.level = 0.05, type = "two.sample", alternative = "one.sided")
power.t.test(delta = mean(cs1_treatment) - mean(cs1_control), sd = cs1_sp, power = 0.80,
             sig.level = 0.05, type = "two.sample", alternative = "one.sided")
# Q. 6–8. Cohen's d, power and sample size for 80% power.
# Ans.  Pooled SD = 33.34 and Cohen's d = 3.70, which is a very large effect (much greater than 0.8).
# Q. 9. Statistical conclusion.
# Ans.  At the 5% level there is sufficient statistical evidence that the Rs. 200 discount coupon increases average customer spending (t = 8.28, df = 18, p < 0.001).
# Q. 10. Business interpretation for the retail marketing manager.
# Ans.  Customers who received the coupon spent about Rs. 123.5 more per visit on average, and the true increase is at least about Rs. 98.
# Case Study 2: Effect of a Personalized Advertisement on Online Sales
# An online retailer wants to determine whether personalized advertisements increase the amount spent by customers compared with standard advertisements.
standard_ad <- c(1250, 1180, 1320, 1210, 1270, 1150, 1290, 1230, 1190, 1300)
personal_ad <- c(1420, 1350, 1480, 1390, 1450, 1310, 1460, 1370, 1340, 1490)
summary(standard_ad); sd(standard_ad)
summary(personal_ad); sd(personal_ad)
# Q. 1. Descriptive statistics for both groups.
# Ans.  Standard advertisement: mean = Rs. 1,239, median = 1,240, SD = 56.46, range 1,150–1,320.
ad_data <- data.frame(
  Advertisement = factor(rep(c("Standard", "Personalized"), each = 10),
                         levels = c("Standard", "Personalized")),
  Spending = c(standard_ad, personal_ad)
)
boxplot(Spending ~ Advertisement, data = ad_data,
        main = "Customer Spending by Advertisement Strategy",
        xlab = "Advertisement", ylab = "Customer Spending (Rs.)",
        col = c("lightgray", "skyblue"))
# Q. 2. Graphical comparison.
# Ans.  The boxplot shows the personalized advertisement group (blue) placed clearly above the standard group, with only a small overlap (1,310–1,320).
# Q. 3. Formulate H0 and H1.
# Ans.  H0: µP = µS – personalized advertisements do not increase average spending.
cs2_result <- t.test(personal_ad, standard_ad,
                     alternative = "greater", var.equal = TRUE)
cs2_result
# Q. 4–6. Test statistic, degrees of freedom, p-value, confidence interval and decision.
# Ans.  Test statistic t = 6.237, degrees of freedom = 18, p-value = 3.483e-06, one-sided 95% confidence interval = 120.57 to ∞.
cs2_sp <- sqrt(((10 - 1) * sd(standard_ad)^2 + (10 - 1) * sd(personal_ad)^2) / (10 + 10 - 2))
cs2_sp
cs2_d <- (mean(personal_ad) - mean(standard_ad)) / cs2_sp
cs2_d
power.t.test(n = 10, delta = mean(personal_ad) - mean(standard_ad), sd = cs2_sp,
             sig.level = 0.05, type = "two.sample", alternative = "one.sided")
power.t.test(delta = mean(personal_ad) - mean(standard_ad), sd = cs2_sp, power = 0.80,
             sig.level = 0.05, type = "two.sample", alternative = "one.sided")
# Q. 7–9. Cohen's d, power and sample size for 80% power.
# Ans.  Pooled SD = 59.87 and Cohen's d = 2.79 – a very large effect (> 0.8): the personalized group's mean is about 2.8 standard deviations higher.
# Q. 10. Statistical conclusion.
# Ans.  At the 5% significance level there is sufficient statistical evidence that personalized advertisements increase average customer spending compared with standard advertisements (t = 6.24, df = 18, p < 0.001).
# Q. 11. Business interpretation for the online retailer.
# Ans.  Personalized advertisements increased average purchase value by about Rs. 167 per customer (about 13.5%), and the true increase is at least about Rs. 121.
# Part C: Case Study 2 – A/B Testing for an E-Commerce Website
# An online retailer redesigned its website.
Dataset
retail2 <- data.frame(
  Customer = 1:40,
  Website = c(
    rep("Old", 20),
    rep("New", 20)
  ),
  Converted = c(
    0,1,0,0,1,0,1,0,0,1,
    0,1,0,0,0,1,0,0,1,0,
    1,1,0,1,1,0,1,0,1,1,
    0,1,1,0,1,1,0,1,1,0
  ),
  Spending = c(
    1200,1800,0,0,2100,0,2400,0,0,1900,
    0,2200,0,0,0,2000,0,0,1700,0,
    2100,2500,0,2300,2700,0,2200,0,2600,2400,
    0,2800,2300,0,2500,2900,0,2700,2600,0
  ),
  Age = c(
    22,25,31,28,35,24,42,30,27,36,
    29,41,33,26,39,23,45,32,28,37,
    24,27,34,29,38,26,44,31,25,35,
    30,40,36,28,42,23,46,33,27,39
  ),
  Loyalty = c(
    "No","Yes","No","No","Yes",
    "No","Yes","No","No","Yes",
    "No","Yes","No","No","No",
    "Yes","No","No","Yes","No",
    "Yes","Yes","No","Yes","Yes",
    "No","Yes","No","Yes","Yes",
    "No","Yes","Yes","No","Yes",
    "Yes","No","Yes","Yes","No"
  ),
  Device = c(
    "Mobile","Desktop","Mobile","Mobile","Desktop",
    "Mobile","Desktop","Mobile","Mobile","Desktop",
    "Mobile","Desktop","Mobile","Mobile","Desktop",
    "Mobile","Desktop","Mobile","Desktop","Mobile",
    "Mobile","Desktop","Mobile","Desktop","Mobile",
    "Desktop","Mobile","Desktop","Mobile","Desktop",
    "Mobile","Desktop","Mobile","Desktop","Mobile",
    "Desktop","Mobile","Desktop","Mobile","Desktop"
  ),
  Campaign = c(
    "Email","Email","Social","Social","Email",
    "SMS","Email","Social","SMS","Email",
    "SMS","Social","Email","SMS","Social",
    "Email","SMS","Social","Email","SMS",
    "Email","Social","Email","Social","Email",
    "SMS","Social","Email","SMS","Social",
    "Email","SMS","Social","Email","SMS",
    "Social","Email","Social","SMS","Email"
  )
)
head(retail2)
str(retail2)
summary(retail2)
# Interpretation:  retail2 has 40 customers and 8 variables. 20 customers saw the Old website and 20 saw the New website.
# Task A: A/B Test — Website Conversion
tab2 <- table(retail2$Website,
              retail2$Converted)
tab2
prop.table(tab2, margin = 1)
chisq.test(tab2)
old_success <- sum(
  retail2$Converted[retail2$Website == "Old"]
)
new_success <- sum(
  retail2$Converted[retail2$Website == "New"]
)
old_n <- sum(retail2$Website == "Old")
new_n <- sum(retail2$Website == "New")
prop.test(
  x = c(old_success, new_success),
  n = c(old_n, new_n)
)
# new_success / new_n - old_success / old_n
# Q. a–g. Contingency table, conversion rates, hypotheses, chi-square test, difference, p-value and decision.
# Ans.  a) Contingency table: Old website – 13 not converted, 7 converted; New website – 7 not converted, 13 converted. b) Conversion rate: Old = 35%, New = 65%. c) H0: Conversion rate is the same for both websites (pOld = pNew).
# Q. Discussion: If the new website has a higher conversion rate but p > 0.05, is the new website useless?
# Ans.  No. A p-value greater than 0.05 only means that the sample does not give strong enough evidence – it does not prove that there is no effect.
# Task B: Spending Among Customers Who Converted
buyers <- subset(retail2,
                 Converted == 1)
buyers
aggregate(Spending ~ Website,
          data = buyers,
          FUN = mean)
t.test(Spending ~ Website,
       data = buyers)
x1 <- buyers$Spending[
  buyers$Website == "New"
]
x2 <- buyers$Spending[
  buyers$Website == "Old"
]
sp <- sqrt(
  ((length(x1)-1)*var(x1) +
   (length(x2)-1)*var(x2)) /
  (length(x1)+length(x2)-2)
)
d <- (mean(x1)-mean(x2))/sp
d
# Q. a–f. Average spending, hypotheses, t-test, mean difference, Cohen's d and interpretation.
# Ans.  a) Average spending among buyers: New website = Rs. 2,507.69 (13 buyers), Old website = Rs. 2,014.29 (7 buyers). b) H0: µNew = µOld (mean spending of buyers is the same).
# Task C: Loyalty and Conversion
loyalty_tab <- table(
  retail2$Loyalty,
  retail2$Converted
)
loyalty_tab
prop.table(loyalty_tab, margin = 1)
chisq.test(loyalty_tab)
# Q. a–e. Contingency table, conversion rates, hypotheses, chi-square test and interpretation.
# Ans.  a–b) Every loyal customer converted (20 of 20, 100%) and no non-loyal customer converted (0 of 20, 0%). c) H0: Loyalty status and conversion are independent.
# Task D: Device Type and Conversion
device_tab <- table(
  retail2$Device,
  retail2$Converted
)
device_tab
prop.table(device_tab, margin = 1)
chisq.test(device_tab)
# Q. a–e. Contingency table, conversion rates by device, hypotheses, chi-square test and digital marketing interpretation.
# Ans.  a–b) Desktop: 12 of 18 converted (66.7%); Mobile: 8 of 22 converted (36.4%). c) H0: Device type and conversion are independent.
# Task E: Campaign and Customer Spending
aggregate(Spending ~ Campaign,
          data = buyers,
          FUN = mean)
model2 <- aov(
  Spending ~ Campaign,
  data = buyers
)
summary(model2)
TukeyHSD(model2)
# Q. a–f. Average spending by campaign, hypotheses, ANOVA, Tukey test and best campaign.
# Ans.  a) Average spending of buyers: Email = Rs. 2,087.5, SMS = Rs. 2,625.0, Social = Rs. 2,437.5. b) H0: Mean spending is equal for all three campaigns.
# Task F: Type I and Type II Errors in A/B Testing
# Statement: “The new website significantly improves conversion.”
# • a) Type I error: concluding that the new website improves conversion when in reality it does not (a false positive – rejecting a true H0).
# • b) Type II error: concluding that the new website does not improve conversion when in reality it does (a false negative – failing to reject a false H0).
# • c) Financial consequences of a Type I error: money spent on rolling out, developing and promoting the new website is wasted, conversions and sales may stay the same or fall, and customers may be disturbed by an unnecessary change.
# • d) Opportunities lost due to a Type II error: the company keeps the old website and misses higher conversion, higher spending per buyer (≈ Rs. 493 more here) and a competitive advantage.
# • e) Error to minimize: for a major, expensive website redesign management usually prefers to minimize the Type I error (so it does not invest heavily in a change that does not work).
# Task G: Power Analysis for an A/B Test
if (!require("pwr")) install.packages("pwr")
library(pwr)
p1 <- 0.10
p2 <- 0.15
h <- ES.h(p1, p2)
h
pwr.2p.test(
  h = h,
  sig.level = 0.05,
  power = 0.80,
  alternative = "two.sided"
)
pwr.2p.test(
  h = h,
  sig.level = 0.05,
  power = 0.90,
  alternative = "two.sided"
)
pwr.2p.test(
  h = ES.h(0.10, 0.30),
  sig.level = 0.05,
  power = 0.80,
  alternative = "two.sided"
)
# Q. a–b. Required sample size for 80% and 90% power.
# Ans.  Effect size h = ES.h(0.10, 0.15) = −0.152 (pwr uses the absolute value 0.152). a) For 80% power the required sample size is n = 680.35 → 681 customers per group (about 1,362 in total). b) For 90% power the required sample size is n = 910.80 → 911 customers per group (about 1,822 in total).
# Q. Discussion (a): Why does a higher desired power require a larger sample?
# Ans.  Power is the probability of detecting a real effect (1 − β).
# Q. Discussion (b): Why is detecting a change from 10% to 15% more difficult than from 10% to 30%?
# Ans.  A change from 10% to 15% is a small effect (h = 0.15), while 10% to 30% is a much larger effect (h = 0.52).
# Q. Discussion (c): What happens to sample size when the desired effect becomes smaller?
# Ans.  Sample size increases sharply as the desired effect becomes smaller.
# Final Reflection Questions
# • 1. p-value vs effect size: the p-value shows how strong the evidence against H0 is; the effect size (e.g.
# • 2. Why not rely only on the p-value: it depends on sample size, says nothing about the size or business value of the effect, and the 0.05 cut-off is arbitrary.
# • 3. 80% power: if the specified effect truly exists, the test will detect it (reject H0) 80% of the time; there is a 20% chance of a Type II error.
# • 4. Larger sample → more power: a larger sample reduces the standard error, so the same true effect produces a larger test statistic and is more likely to be detected.
# • 5. Type I/II errors and decisions: a Type I error leads to investing in a strategy that does not work; a Type II error leads to rejecting a strategy that would have worked.
# • 6. Significant but not important: yes – with very large samples even a tiny difference (e.g.
# • 7. Important but not significant: yes – Task A shows a 30-point increase in conversion that is not significant (p = 0.114) because the sample is small.
# • 8. Sample size before an A/B test: it ensures the test has enough power to detect a meaningful effect, avoids wasting time on an underpowered test, and stops the test from running longer than needed.
# Conclusion:
# Hypothesis testing showed that the new promotional campaign significantly increased average spending from Rs. 503 to Rs. 606.5 (t = 10.87, p < 0.001, Cohen's d = 4.86, power ≈ 100%). The discount coupon and personalized advertisement case studies also showed significant and large increases in spending. In the e-commerce A/B test, the new website raised conversion from 35% to 65%, but this was not statistically significant (p = 0.114) because of the small sample. Among buyers, however, the new website gave significantly higher spending (≈ Rs. 493 more, p < 0.001). Loyalty was strongly associated with conversion, SMS and Social campaigns produced the highest spending, and power analysis showed that about 681 customers per group are needed to detect an increase from 10% to 15% conversion with 80% power.
