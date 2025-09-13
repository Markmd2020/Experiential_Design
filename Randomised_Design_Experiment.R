#Exercise 1.26

#Load libraries
library(tidyverse)
library(gmodels)

# Create a dataframe 
data <- data.frame(
    Pelvetia = c(2.04, 1.97, 2.06, 2.01, 1.95),
    Fucus_vesiculosus = c(2.17, 2.25, 2.11, 2.07, 2.14),
    Ascophyllum = c(1.93, 2.08, 2.03, 2.05, 2.13),
    Laminaria = c(1.94, 2.02, 1.93, 1.85, 1.97)
)
  
#Explore data
head(data)
  
#Transform data to long format to enable analysis
data1 <- data %>%
  pivot_longer(cols=everything(),values_to="Measurement",
               names_to="Treatment")
head(data1)
data1$Treatment <- as.factor(data1$Treatment)#Convert to factor

#Descriptive Statistics
tapply(data1$Measurement,data1$Treatment,FUN = summary)

contrasts(data1$Treatment) <- contr.sum(length(levels(data1$Treatment)))#Set up constraint appropriately
z.lm <- lm(Measurement ~ Treatment,data=data1) # Fit the one way ANOVA 
anova(z.lm)

#EDA
data1 %>%,
ggplot(.,aes(x=Treatment,y=Measurement)) +
  geom_boxplot()

#ANOVA
z.aov <- aov(Measurement~Treatment,data=data1)
summary(z.aov)

#Examine residuals
par(mfrow=c(2,2))
plot(z.aov,ask=F)

#Table of means
model.tables(z.aov,type="means",se=TRUE)

#Multiple comparison
#This test is suitable for unplanned comparisons
TukeyHSD(z.aov)
par(mfrow=c(1,1))
plot(TukeyHSD(z.aov,ordered=F),las=1,cex.axis=0.5)

#Using linear comparison for planned contrast
fit.contrast(z.aov,"Treatment",rbind(" F vs A,L,P" =c(-1/3,1,-1/3,-1/3)), conf=0.95,  df=T)
