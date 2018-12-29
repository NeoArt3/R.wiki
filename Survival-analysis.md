library("devtools")
library("dplyr")
library("ggplot2")
library("GGally")
library("psych")
library("rlms")
library("tcltk")

#install.packages("rpart")
library(rpart)


# Install and load the survival package

#install.packages("survival")
library(survival)


#install.packages("ISwR")
library(ISwR)

#install.packages("survminer")
library(survminer)

#install.packages("ggpubr")


# sort the aml data by time
aml <- aml[order(aml$time),]

print(aml)

# Create graph of length of time that each subject was in the study
with(aml, plot(time, type="h"))

# Create the life table survival object for aml
# The functions survfit() and Surv() create a life table survival object.
# The life table object is passed to the plot() function to create the KM plot.
aml.survfit <- survfit(Surv(time, status == 1) ~ 1, data=aml)

# Plot the Kaplan-Meier curve for aml.
# By default, R includes the confidence interval. 
plot(aml.survfit, xlab = "Time (weeks)", ylab="Proportion surviving", main="Survival in AML")

# The summary() function displays the life table
summary(aml.survfit)

# Create aml life tables and KM plots broken out by treatment (x,  "Maintained" vs. "Not maintained")
surv.by.aml.rx <- survfit(Surv(time, status == 1) ~ x, data = aml)

summary(surv.by.aml.rx)

# Plot KM 
plot(surv.by.aml.rx, xlab = "Time", ylab="Survival",col=c("black", "red"), lty = 1:2, main="Kaplan-Meier Survival vs. Maintenance in AML")

# Add legend
legend(100, .6, c("Maintained", "Not maintained"), lty = 1:2, col=c("black", "red"))

# Perform the log rank test using the R function survdiff().

surv.diff.aml <- survdiff(Surv(time, status == 1) ~ x, data=aml)

surv.diff.aml

# Cox Proportional Hazards regression
# melanoma data set from ISwR package, described in Dalgaard Chapter 12. 
# install the ISwR package and load the library into R.
# The ISwR package currently only appears to be available for older versions of R




help(melanom) # description of the melanoma data
glimpse(melanom)

# The log rank test is a special case of the cox proportional hazard regression analysis.
# The same analysis can be performed using the R function coxph().
# melanoma example using a log-rank test.
surv.diff.sex <- survdiff(Surv(days, status == 1) ~ sex, data = melanom)

surv.diff.sex

# melanoma analysis using Cox proportional hazards regression
coxph.sex <- coxph(Surv(days, status == 1) ~ sex, data = melanom)

summary(coxph.sex)

survfit(Surv(time, status == 1) ~ x, data = aml)
plot(survfit(Surv(time, status == 1) ~ x, data = aml))

S<- survfit(coxph.sex)
S
survexp(S,data=melanom)	


# melanoma Cox analysis including covariate ulcer thickness

# Plot the thickness values and log(thickness)
hist(melanom$thick)

hist(log(melanom$thick))

# The Cox PH analysis of melanoma data including covariate log(thick)

coxph.sex.thick <- coxph(Surv(days, status == 1) ~ sex + log(thick), data = melanom)

summary(coxph.sex.thick)

# Examine thickness by sex
boxplot(log(melanom$thick) ~ melanom$sex)

t.test(log(melanom$thick) ~ melanom$sex)

# Test of proportional hazards assumption
coxph.sex <- coxph(Surv(days, status == 1) ~ sex, data = melanom)

cox.zph(coxph.sex)

coxph.sex <- coxph(Surv(time, status == 1) ~ 1, data=aml)
aml.survfit <- survfit(coxph.sex)
plot(aml.survfit, xlab = "Time (weeks)", ylab="Proportion surviving", main="Survival in AML")
summary(aml.survfit)



#Готовая модель
help(aml)
glimpse(aml)
describe(aml)

x <- aml
write.csv(x, file = "F:\\Data Science\\R\\Data1.csv", row.names = FALSE)

table1 <- data.frame(aml)
table1

t <- survfit(coxph(Surv(time, status == 1) ~ 1, data=aml))
plot(t, xlab = "Time (weeks)", ylab="Proportion surviving", main="Survival in AML")
summary(t)

help(melanom) # description of the melanoma data
glimpse(melanom)

y <- melanom
write.csv(y, file = "F:\\Data Science\\R\\Data2.csv", row.names = FALSE)

table2 <- data.frame(melanom)
table2
table21 <- data.frame(melanom$no)
table21



t2 <- survfit(coxph(Surv(days, status == 1) ~ sex, data = melanom))
plot(t2, xlab = "Time (days)", ylab="Proportion surviving", main="Survival in AML")
summary(t2)



s <-read.table("F:\\Data Science\\R\\Sotr.csv", header = TRUE, sep = ";", na.strings = c("",NA), stringsAsFactors=FALSE)
str(s)
head(s)


s$event = 1
s$event[is.na(s$Data2)] = 0
table(s$event)
s

t3 <- survfit(coxph(Surv(stag, event) ~ 1, data=s))
plot(t3, xlab = "Стаж, мес", ylab="Вероятность увольнения", main="% текучести")
summary(t3)

t_ <- coxph(Surv(stag, event) ~ as.factor(Dol), data=s)
summary(t_)
t4 <- survfit(coxph(Surv(stag, event) ~ as.factor(Dol), data=s))
plot(t4, xlab = "Стаж, мес", ylab="Вероятность увольнения", main="% текучести")
summary(t4)

help(ggsurvplot)
ggsurvplot(t4,data=s, ggtheme = theme_bw(), palette = c("#E7B800", "#2E9FDF"))

exp <- list(summary(t4))
print(exp)
reshape(summary(t4), direction = "wide")

aggregate(x=exp, data = time, mean)


write.table(x, "clipboard", sep ="\t", col.names = NA)

saveRDS (file= "Tek.RDS", exp)
myfile <- readRDS("Tek.RDS")
write.csv(myfile, file = "F:\\Data Science\\R\\Tek.csv", row.names = FALSE)

write.table(myfile, file = "F:\\Data Science\\R\\Tek.csv", row.names = TRUE, col.names = TRUE, sep =" ")


s1 <- coxph(Surv(stag, event) ~ as.factor(Dol), data=s)
summary(s1)



