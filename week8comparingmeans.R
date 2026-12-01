#--------------------------------------------------------
# Biostatistic practical using R Software (2026) Week 8 MPH compare means
#--------------------------------------------------------
# Muhammad Adil ZA
#--------------------------------------------------------
# T-test, anova, pair t-test
#--------------------------------------------------------
# Topic learning outcomes 
#1. Select paired or independent mean-comparison methods.
#2. Check distributional and variance assumptions.
#3. Interpret and report estimates, confidence intervals and tests.
#--------------------------------------------------------
setwd("~/Desktop/Medical Statistic/R MPH IIUM/stat7311")
library(foreign)  # library to read .sav (SPSS) and .dta (STATA) files
data.sav = read.spss("healthstatus.sav", to.data.frame = TRUE)  #SPSS

#independent t-test
library(readxl)
library(ggplot2)
library(car)
library(psych)
describeBy(data.sav$sbp, data.sav$sex)
describeBy(data.sav$BMI, data.sav$smoking)
leveneTest(data = data.sav, BMI ~ smoking) # another assumption for in t test, must have equal variance, homoscedasticity
# null hypothesis, no variance diff btw male and female 
# p value not sig, do not reject null, no variance diff
t.test(data = data.sav, sbp ~ sex)
t.test(data = data.sav, sbp ~ sex, var.equal=TRUE)
t.test(data = data.sav, BMI ~ smoking, var.equal=FALSE)

#one sided p value 
# in 2 sided female is 0.8 mmHg higher than male and p value not sig 0.6699
# in 1 sided we want to test whether female is less than male with p value not sig 0.665, -0.8 with 95% ci (-inf, +3.83)
t.test(data = data.sav, sbp ~ sex, alternative = "less", var.equal=TRUE)

#pair t-test
describe(data.sav$wt)
sd(data.sav$wt)
describe(data.sav$wt2)
sd(wt2)
t.test(wt,wt2,paired = TRUE) # p value sig, reject null, there is sig diff of wt before and after 

attach(data.sav)
describe(data.sav$BMI)
describe(data.sav$BMI2)
t.test(BMI, BMI2,paired = TRUE) 

#assumption for anova - normality, equal variance
attach(data.sav)
describeBy(data.sav$sbp,data.sav$exercise,mat=TRUE) 
leveneTest(data = data.sav, sbp ~ exercise)
fit <- aov(sbp ~ exercise, data=data.sav)
summary(fit)
TukeyHSD(fit) #post hoc test if p value is significant, if levene not fullfilled use Tamhane's T2 

install.packages("lsr")
library(lsr)
etaSquared(fit)

describeBy(data.sav$wt2,data.sav$exercise,mat=TRUE)
leveneTest(data = data.sav, wt2 ~ exercise)
fit <- aov(wt2 ~ exercise,data=data.sav)
summary(fit)
TukeyHSD(fit) #post hoc test if p value is significant

install.packages("PMCMRplus")
library(PMCMRplus)
tamhaneT2Test(sbp ~ exercise, data = data.sav)

install.packages("ggpubr")
library("ggpubr")
ggline(data.sav, x = "exercise", y = "sbp", 
       add = c("mean_ci"), 
       order = c("Low", "Moderate", "High"),
       ylab = "SBP (mmHg)", xlab = "Exercise") +
       scale_y_continuous(breaks = seq(110, 130, by = 2))
