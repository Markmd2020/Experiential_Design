#Exercise 2.17#

#Load libraries
library(tidyverse)

#Create Data frame
data <- data.frame(
    Assembler = c(1,2, 3, 4),
    A = c(10, 5, 6, 4),
    B = c(13, 10, 12, 8),
    C = c(9, 5, 5, 4),
    D = c(14, 10, 10, 11),
    E = c(11, 6, 6, 6),
    stringsAsFactors = FALSE
)
  

head(data)

#Transpose data to enable analysis
data1  <- data %>% 
  pivot_longer(cols=c("A","B","C","D","E"),names_to="Work_Plan",values_to="Components_Assembled")

#Convert Work Plan and Assembler to a factor
data1$Work_Plan <- as.factor(data1$Work_Plan)
data1$Assembler <- as.factor(data1$Assembler)
  
head(data1)

#Descriptive Statistics
tapply(data1$Components_Assembled,data1$Work_Plan,FUN = summary)

#EDA
boxplot(Components_Assembled ~ Work_Plan,data=data1,
        ylab="Components Assembled",
        xlab="Work Plan")

#Work plans B and E results on higher number of components assembled

#Model/ANOVA
contrasts(data1$Work_Plan) <- contr.sum(length(levels(data1$Work_Plan)))#Set up constraint appropriately
z.lm <- lm(Components_Assembled ~ Work_Plan + Assembler,data=data1) # Fit the one way ANOVA 
z_aov <-anova(z.lm)
summary(z_aov)

#The p-value indicates that there is a signficant difference for the five types of working plan

#Examine model residuals
par(mfrow=c(2,2))
plot(z.lm,ask=F)
par(mfrow=c(1,1))

#The assumption of normality is largely met except for a few observations
#However the assumptions of constant mean and constant variance are not met
#We can see from the lack of a straight red line on plots on the top and bottom respectively on the left hand side

#Table of means
z.aov <- aov(Components_Assembled ~ Work_Plan + Assembler,data=data1)
model.tables(z.aov,type="means",se=TRUE)

#Unplanned Comparisons - Tukey HSD
par(mar = c(5, 5, 5, 5))
TukeyHSD(z.aov)
plot(TukeyHSD(z.aov,which="Work_Plan",ordered=F),las=1,cex.axis=0.5)

#Using linear comparison for planned contrast of B&D Versus Rest
gmodels::fit.contrast(z.aov,"Work_Plan",rbind(" B&D vs A,C,E" =c(-2,3,-2,3,-2)), conf=0.95,  df=T) 


    