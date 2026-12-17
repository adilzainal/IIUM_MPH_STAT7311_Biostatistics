#--------------------------------------------------------
# Biostatistic practical using R Software (2026) Week 10 MPH Non parametric
#--------------------------------------------------------
# Muhammad Adil ZA
#--------------------------------------------------------
# Bivariate data analysis continued
#--------------------------------------------------------
#Non parametric test (mann whitney, kruskall wallis, wilcoxon, spearman, friedman)


setwd("~/Desktop/Medical Statistic/R MPH IIUM/stat7311")
library(foreign)  # library to read .sav (SPSS) and .dta (STATA) files
data.sav = read.spss("healthstatus.sav", to.data.frame = TRUE)  #SPSS
########################################################################################
#1. mann whitney u test 
#2. kruskall wallis test
#3. wilcoxon signed rank test
#4. correlation (spearman)
#5. friedman test 

########################################################################################

#mann whitney u test / wilcoxon rank sum test (non parametric for independent t-test)
library(psych)
library(purrr)
library(dplyr)
data.sav %>%
  group_by(sex) %>%
  reframe(
    stat = names(summary(wt)),
    value = as.numeric(summary(wt)))
describeBy(data.sav$wt, data.sav$sex)
tapply(data.sav$wt, data.sav$sex, IQR, na.rm = TRUE)
library(pastecs)
attach(data.sav)
wilcox.test(wt ~ sex, data=data.sav) 

describeBy(data.sav$wt2, data.sav$sex)
wilcox.test(wt2 ~ sex, data=data.sav)
tapply(data.sav$wt2, data.sav$sex, IQR, na.rm = TRUE)
library("ggpubr")
ggboxplot(data.sav, x = "sex", y = "wt", 
          color = "sex", palette = c("#FF3300", "#964B00"),
          order = c("Female", "Male"),
          ylab = "Weight before intervention (kg)", xlab = "Sex")

########################################################################################

#kruskall wallis (non parametric for anova)
describeBy(data.sav$wt, data.sav$exercise)
kruskal.test(wt ~ exercise, data = data.sav)
tapply(data.sav$wt, data.sav$exercise, IQR, na.rm = TRUE)
attach(data.sav)
pairwise.wilcox.test(data.sav$wt, data.sav$exercise,
                     p.adjust.method = "BH")   #post hoc test if the p value is significant, Bonferroni Holm test

library("ggpubr")
ggboxplot(data.sav, x = "exercise", y = "wt", 
          color = "exercise", palette = c("#FF3300", "#E7B800", "#00FFFF"),
          order = c("Low", "Moderate", "High"),
          ylab = "Weight", xlab = "Exercise")

describe.by(data.sav$sbp, data.sav$exercise)
kruskal.test(sbp ~ exercise, data = data.sav)
pairwise.wilcox.test(data.sav$sbp, data.sav$exercise,
                     p.adjust.method = "BH")   #post hoc test if the p value is significant

library("ggpubr")
ggboxplot(data.sav, x = "exercise", y = "sbp", 
          color = "exercise", palette = c("#FF3300", "#E7B800", "#00FFFF"),
          order = c("Low", "Moderate", "High"),
          ylab = "Systolic", xlab = "Exercise")

########################################################################################

#wilcoxon signed rank test (non parametric for pair t -test)
summary(data.sav$wt)
summary(data.sav$wt2)
IQR(data.sav$wt)
IQR(data.sav$wt2)
wilcox.test(data.sav$wt, data.sav$wt2, paired=TRUE) 

########################################################################################
#friedman test 
library(tidyverse)
library(ggpubr)
library(rstatix)
install.packages("datarium")
library(datarium)
data("selfesteem", package = "datarium")
head(selfesteem, 3)

selfesteem <- selfesteem %>%
  gather(key = "time", value = "score", t1, t2, t3) %>%
  convert_as_factor(id, time)
head(selfesteem, 3)

selfesteem %>%
  group_by(time) %>%
  get_summary_stats(score, type = "common")

friedmanresult1 <- selfesteem %>% friedman_test(score ~ time |id)
friedmanresult1
#p<0.05 significant

#post hoc test  
pwc <- selfesteem %>%
  pairwise_wilcox_test(
    score ~ time, paired = TRUE,
    p.adjust.method = "bonferroni"
  )
pwc
#significant if p<0.05

ggboxplot(selfesteem, x = "time", y = "score")

########################################################################################

#correlation 
plot(data.sav$wt, data.sav$hcy, main="Scatterplot Example", 
     xlab="Weight ", ylab="Hcy ", pch=20)

plot(data.sav$sbp, data.sav$dbp, main="Scatterplot new", 
     xlab="Systolic ", ylab="Diastolic ", pch=20)

abline(lm(data.sav$dbp~data.sav$sbp), col="brown") # regression line (y~x) 
lines(lowess(data.sav$dbp,data.sav$sbp), col="green") # lowess line (x,y)
# Simple Scatterplot
plot(data.sav$sbp, data.sav$dbp, main="Scatterplot Example", 
     xlab="SBP ", ylab="DBP ", pch=19)

# Add fit lines
abline(lm(data.sav$hcy~data.sav$wt), col="red") # regression line (y~x) 
lines(lowess(data.sav$wt,data.sav$ht), col="blue") # lowess line (x,y)


library(Hmisc)
cor.test(data.sav$hcy, data.sav$wt, method=c("pearson")) #normally distributed data

cor.test(data.sav$hcy, data.sav$exercise, method=c("spearman")) #non-normally distributed data

data.sav$exercise2 <- factor(data.sav$exercise, levels = c("Low", "Medium", "High"), ordered = TRUE)
cor.test(as.numeric(data.sav$exercise2), as.numeric(data.sav$hcy), method = "kendall")

cor.test(data.sav$sbp, data.sav$dbp, method=c("kendall")) #non-normally distributed data
#kendall for ordinal data 
#r <0.3 very weak, 0.3-0.5< is weak, 0.5-0.7 is moderate, >0.7 is strong
#interpret correlation coefficent = 1.-value 2.direction 3.p-value

########################################################################################


