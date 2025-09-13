#Exercise 4.13####

#Load libraries
library(lme4)
library(gmodels)

#Read data
data <- read.csv("C:/Data/M924/Cathode.csv")
head(data)
str(data)
#Convert Machine and Head As Factor
data$Machine <- factor(data$Machine,levels=c("A","B","C"))
data$Head <- factor(data$Head,levels=1:4,labels=c("1","2","3","4"))

#Create a Nested Term for Head within machine
data$Machine.Head <- factor(paste(data$Machine,data$Head))

#Summary Statistics
summary(data)
summary(data$Strain)


#EDA
boxplot(Strain ~ Machine,data=data,ylabel="Strain")

#There isn't much variation per machine

#Since the Head is selected by a sample we treat it as a random effect
#and Machine as a fixed one

#ANOVA
z.aov <- aov(Strain ~ Machine + Error(Machine.Head),data=data)
summary(z.aov)


#Plot residuals
#Need to build a linear regression model
z.lm <- lm(Strain ~ Machine + Machine.Head,data=data)
anova(z.lm)

par(mfrow=c(2,2))
plot(z.lm,ask=F)
par(mfrow=c(1,1))

#Assess percentage of variability due to heads
z_lmer <- lmer(Strain ~ Machine + (1|Machine.Head),data=data)
summary(z_lmer)
Total_Variance <- 4.205 + 10.646
Variability_Head <- 4.205/Total_Variance
