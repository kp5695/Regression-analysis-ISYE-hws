## Setting the working directory and reading file
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

## Analysis of Antler Data
antler_data = read.csv("hw4-s26-antlers.csv", header = TRUE)

## Side by Side Boxplot
library(ggplot2)
ggplot(antler_data, aes(x=Species, y=Length))+ 
  geom_boxplot() + 
  theme(axis.text.x  = element_text(angle=90, vjust=0.5))+
  ggtitle("Antler lengths in Inches by Species - ANOVA")

# apply ANOVA
model = aov(Length ~ Species, data=antler_data)

## More extensive output
summary(model)
qf(0.95, 3, 81)

## Pairwise comparison
TukeyHSD(aov(Length ~ Species, data=antler_data), conf.level = 0.95)

plot(TukeyHSD(model))

