#Exercise 3.15#

#Load libraries
library(gmodels)

# Creating the dataframe
data <- data.frame(
  Shelf_Position = c(rep("Bottom",3),rep("Middle",3),rep("Top",3)),
  Aisle_Position = c(rep(c(rep("Nearest",3), rep("Furthest",3)),3)),  
  Sales = c(45, 39, 37,40,36, 47,66, 76, 64,37, 40, 28,53, 48, 58,34, 45, 58)
)

# Viewing the dataframe
head(data)
str(data)

#Convert treatment levels to a factor
data$Shelf_Position  <- factor(data$Shelf_Position,levels=c("Bottom","Middle","Top"))
data$Aisle_Position  <- factor(data$Aisle_Position,levels=c("Nearest","Furthest"))

#Explore data
summary(data)   

#Descriptive Statistics
tapply(data$Sales,data$Shelf_Position,FUN = summary)
tapply(data$Sales,data$Aisle_Position,FUN = summary)


#Boxplot of interaction term of both treatments
par(mfrow=c(1,2))
boxplot(Sales~Shelf_Position,data=data)
boxplot(Sales~Aisle_Position,data=data)

boxplot(Sales ~ Shelf_Position:Aisle_Position, data)

#Interaction Plot
par(mfrow=c(1,1))
with(data,interaction.plot(Shelf_Position,Aisle_Position,Sales))

#Fit an ANOVA model with both treatments and an interaction term
contrasts(data$Shelf_Position) <- contr.sum(length(levels(data$Shelf_Position)))
contrasts(data$Aisle_Position) <- contr.sum(length(levels(data$Aisle_Position)))
z_aov <- aov(Sales ~ Shelf_Position + Aisle_Position +Shelf_Position: Aisle_Position,data=data)
summary(z_aov) 

#Refit the model without interaction term
z_aov1 <- aov(Sales ~ Shelf_Position + Aisle_Position,data=data)
summary(z_aov1)


#Explore model assumptions
par(mfrow=c(2,2))
plot(z_aov1,ask=F)


#Calculate table of means
model.tables(z_aov1,type="means",se=TRUE)

#Unplanned Comparisons
z.av <- aov(Sales ~ Shelf_Position * Aisle_Position, data = data)
(z   <- TukeyHSD(z.av, which='Shelf_Position:Aisle_Position'))

