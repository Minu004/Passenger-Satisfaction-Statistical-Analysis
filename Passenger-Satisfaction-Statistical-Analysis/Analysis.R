library(caret)
library(pROC)
library(corrplot)
library(ggplot2)  

getwd()
setwd("D:\\SLIIT\\Y3 S1\\TPSM\\NewR")
getwd()
list.files()

train_data_original <- read.csv("train.csv")
test_data_original  <- read.csv("test.csv")

data <- rbind(train_data_original, test_data_original)

data <- data[, !(names(data) %in% c("Unnamed..0", "id", "X", "Unnamed..0.1"))]

data <- na.omit(data)

names(data) <- make.names(names(data))

data$satisfaction   <- as.factor(data$satisfaction)
data$Gender         <- as.factor(data$Gender)
data$Customer.Type  <- as.factor(data$Customer.Type)
data$Type.of.Travel <- as.factor(data$Type.of.Travel)
data$Class          <- as.factor(data$Class)

data$satisfaction_binary <- ifelse(data$satisfaction == "satisfied", 1, 0)
data$satisfaction_binary <- as.factor(data$satisfaction_binary)

data$Respect_Score <- rowMeans(data[, c("Checkin.service", "On.board.service", "Inflight.service")])

data$Respect_Category <- ifelse(data$Respect_Score > 3.5, "High Respect", "Low Respect")
data$Respect_Category <- as.factor(data$Respect_Category)

set.seed(123)
train_index <- createDataPartition(data$satisfaction_binary, p = 0.8, list = FALSE)

train_data <- data[train_index, ]
test_data  <- data[-train_index, ]

summary(train_data)

prop.table(table(train_data$satisfaction)) * 100  #percentage distribution of each category in the satisfaction column

ggplot(train_data, aes(x = Respect_Category, fill = satisfaction)) +
  geom_bar(position = "dodge", color="black") +
  labs(title = "Passenger Satisfaction based on Respect Level", 
       x = "Level of Respect Received", 
       y = "Count") +
  theme_minimal()

barplot(table(train_data$satisfaction),
        main = "Distribution of Passenger Satisfaction",
        col = c("lightblue", "lightgreen"))

hist(train_data$Age,
     main = "Age Distribution",
     col = "lightgreen",
     xlab = "Age")


numeric_data <- train_data[sapply(train_data, is.numeric)]
cor_matrix <- cor(numeric_data)  #Computes correlation between all numeric columns

corrplot(cor_matrix,
         method = "color",
         type = "upper",
         tl.cex = 0.5,
         tl.col = "black",
         number.cex = 0.5)

print("Chi-Square Test for Respect Category and Satisfaction:")
chisq.test(table(train_data$Respect_Category, train_data$satisfaction))

chisq.test(table(train_data$Class, train_data$satisfaction))
t.test(Departure.Delay.in.Minutes ~ satisfaction, data = train_data)


model <- glm(satisfaction_binary ~ Age + Flight.Distance +
               Inflight.wifi.service + Ease.of.Online.booking +
               Seat.comfort + Inflight.entertainment +
               Respect_Score + Cleanliness + 
               Departure.Delay.in.Minutes + 
               Class + Type.of.Travel + Customer.Type,
             data = train_data,
             family = binomial)

summary(model)

probabilities <- predict(model, newdata = test_data, type = "response")

predicted_class <- ifelse(probabilities > 0.5, 1, 0)
predicted_class <- as.factor(predicted_class)

confusionMatrix(predicted_class, test_data$satisfaction_binary)

roc_obj <- roc(as.numeric(as.character(test_data$satisfaction_binary)), probabilities)
plot(roc_obj, main = "ROC Curve")
auc(roc_obj)