### Package Setup
install.packages("readxl")
install.packages("ggthemes")
library(readxl)
library(ggplot2)
library(ggthemes)
library(scales)
library(dplyr)


### Data Setup
cars <- read_excel("C:/Users/dgpeb/Downloads/Cars Data 2015 (5).xlsx")
cars <- subset(cars, Make == "BMW" | Make == "Hyundai" |
                 Make == "Kia" | Make == "Nissan")
bmw <- subset(cars, Make == "BMW")
hyu <- subset(cars, Make == "Hyundai")
kia <- subset(cars, Make == "Kia")
nis <- subset(cars, Make == "Nissan")


### Part I
## A - Acc030 Analysis
# 1. Descriptive Statistics
summary(bmw$Acc030)
summary(hyu$Acc030)
summary(kia$Acc030)
summary(nis$Acc030)

# 2. Boxplot
ggplot(cars, aes(x = Make, y = Acc030)) +
  geom_boxplot()


## B - Makes Analysis
# 1. Pie Chart of Types
typepct <- cars %>%
  count(Type) %>%
  mutate(percent = n / sum(n),
         label = scales::percent(percent)) %>%
  arrange(Type)

ggplot(typepct, aes(x = "", y = percent, fill = Type)) +
  geom_col() +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5),
            size = 3) +
  coord_polar(theta = "y", start = 0) +
  theme_void() +
  scale_fill_brewer(palette="Set2")

# 2. Drive Barplot
ggplot(cars, aes(x = Drive)) +
  geom_bar(fill = "#BCA6E3") +
  labs(x = "Drive Type", y = "Count")


### Part II
## A - Highway Mileage
summary(cars$HwyMPG)
hwy <- lm(cars$HwyMPG ~ 1)
summary(hwy)

## B - Normal Probability Plot
qqnorm(cars$HwyMPG)
qqline(cars$HwyMPG, col="#BCA6E3", lwd = 2)

## C - Highway Mileage 90% CI
confint(hwy, level = 0.9)


### Part III
## A-B - Wheelbase (< 111 and >= 111) & U-Turn Analysis
wheel_1 <- subset(cars, Wheelbase < 111)
wheel_2 <- subset(cars, Wheelbase >= 111)
sum(wheel_1$UTurn)/length(wheel_1$UTurn)
sum(wheel_2$UTurn)/length(wheel_2$UTurn)

t.test(wheel_1$UTurn, wheel_2$UTurn, 
       alternative = "two.sided", mu = 0,
       paired = FALSE,
       var.equal = FALSE, 
       conf.level = 0.99)

## C - Normal Probability Plot (Wheelbase < 111)
qqnorm(wheel_1$UTurn)
qqline(wheel_1$UTurn, col="#BCA6E3", lwd = 2)

## D - Normal Probability Plot (Wheelbase >= 111)
qqnorm(wheel_2$UTurn)
qqline(wheel_2$UTurn, col="#BCA6E3", lwd = 2)


### Part IV
## A-B - Scatterplot of Two Quant. Variables
ggplot(cars, aes(x = HwyMPG, y = CityMPG, color = Make)) +
  geom_point(size = 3) +
  theme_minimal() +
  scale_color_brewer(palette="Set2") 

## C - Correlation of Two Quant. Variables
cor(cars$HwyMPG, cars$CityMPG)


### Part IV
## A-B - Regression Using Two Quant. Variables 
mpg_lm <- lm(CityMPG ~ HwyMPG, cars)
summary(mpg_lm)

## C - Prediction using Regression Model
assumed_x = 35
y_hat = -1.88161 + 0.77603*(assumed_x)
y_hat

## D - R Squared of Model
summary(mpg_lm)$r.squared

## E - x's Utility in Predicting Y
summary(mpg_lm)$coefficients[, "t value"]
n <- nrow(cars)
2 * pt(13.621302, n - 2, lower.tail = FALSE)


### Part VI
anova <- aov(HwyMPG ~ Make, data = cars)
summary(anova)