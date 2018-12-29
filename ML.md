library(reshape2)
library(dplyr)
library(ggplot2)
library(rpart)
library(party)
library(caret)
library(randomForest)
library(Metrics)
library(xgboost)
library(svm)

names(getModelInfo())

install.packages("xgboost")
install.packages("Metrics","https://CRAN.R-project.org/package=Metrics", dependencies = TRUE)
install.packages("svm", repos = "https://cran.rstudio.com", dependencies = TRUE)
help(xgboost)

#Исходные данные
dataset <- read.csv("F:\\Data Science\\R\\Sale.csv", header = TRUE, sep = ";", dec=",")
head(dataset)

ggplot(dataset, aes(x=S, y=Obor))+ geom_point(size=3)+
  ggtitle("Оборот & Площадь (scatter plot)")+
  xlab("Площадь") +
  ylab("Оборот")

#Регрессия (МНК)
fit_2 <- lm(data=dataset, Obor  ~ S )
fit_2
summary(fit_2)


ggplot(dataset, aes(x=S, y=Obor))+
  geom_point(size=3)+
  geom_line(aes(x=S, y=predict(fit_2, dataset)),col='red',lwd=1)+
  ggtitle("Оборот & Площадь (scatter plot)")+
  xlab("Площадь")+
  ylab("Оборот")


y_pred <- predict(fit_2, newdata = dataset)
results <- cbind(y_pred, dataset$Obor, dataset$S)
colnames(results) <- c("predicted", "actual", "S")
results <- as.data.frame(results)
results



#Разделение выборки
trindex = sample(1:nrow(dataset), nrow(dataset)*0.8)
training_set = dataset [trindex, ] # тренировочные данные
test_set = dataset [-trindex, ]   # тестовые данные

head(training_set)
summary(training_set)
summary(test_set)




#Тест на нормальность распределения
shapiro.test(training_set$Obor)
shapiro.test(training_set$S)

#Полиномиальная модель
training_set$Level2 = training_set$S^2
training_set$Level3 = training_set$S^3
training_set$Level4 = training_set$S^4
poly_reg = lm(Obor~S+Level2+Level3+Level4, data = training_set)
summary(poly_reg)


ggplot(training_set, aes(x=S, y=Obor))+
  geom_point(size=3)+
  geom_line(aes(x=S, y=predict(poly_reg, training_set)),col='red',lwd=1)+
  ggtitle("Оборот & Площадь (scatter plot)")+
  xlab("Площадь")+
  ylab("Оборот")

#Decision Tree («Дерево решений»)
dTree <-  rpart(formula = Obor ~ S,
data = training_set,
control = rpart.control(minsplit = 3))
summary(dTree)

ggplot(training_set, aes(x=S, y=Obor))+
  geom_point(size=3)+
  geom_line(aes(x=S, y=predict(dTree, training_set)),col='red',lwd=1)+
  ggtitle("Оборот & Площадь (scatter plot)")+
  xlab("Площадь")+
  ylab("Оборот")

#Random Forest («Случайный лес»)
rndForest = randomForest(x = training_set[4],
y = training_set$Obor,ntree = 3)


ggplot(training_set, aes(x=S, y=Obor))+
  geom_point(size=3)+
  geom_line(aes(x=S, y=predict(rndForest, training_set)),col='red',lwd=1)+
  ggtitle("Оборот & Площадь (scatter plot)")+
  xlab("Площадь")+
  ylab("Оборот")


#SVR (Метод опорных векторов)
fitSVM = svm(formula = Сколько.книг ~ Скорость.чтения,
data = training_set,
type = "eps-regression",
kernel = "radial")

#KNN (Метод k-ближайшего соседа)
install.packages("svm", repos = "https://cran.rstudio.com", dependencies = TRUE)

fitKNN <- knn.reg(training_set[5], test_set[5], training_set[,4], k = 5)


#Прогноз
pred_dTree <- predict(dTree, newdata = test_set)
results <- cbind(pred_dTree, test_set$Obor, test_set$S)
colnames(results) <- c("predicted", "actual", "S")
results <- as.data.frame(results)
results

#Оценка эффективности моделей
MAE_dTree <- mae( pred_dTree, test_set$Obor)
MAE_dTree

RMSE_dTree <- rmse( pred_dTree, test_set$Obor)
RMSE_dTree

Rsq_dTree <- RSQ(pred_dTree, test_set$Obor)

#ДРУГИЕ ПАКЕТЫ (https://habr.com/company/infopulse/blog/305692/)
#Пакет MICE — позаботиться о пропущенных значениях
#Пакет rpart: давайте разделим данные
rpart_tree <- rpart(formula = Species~., data=iris, method ="class")
summary(rpart_tree)
plot(rpart_tree)

#PARTY: давайте снова разделим данные
party_tree <- ctree(formula=Species~. , data = iris)
plot(party_tree)

# CARET: (классификация и регрессионное обучение)- train(formula, data, method)
Lm_model <- train(Sepal.Length~Sepal.Width + Petal.Length + Petal.Width, data=iris, method = "lm")
summary(Lm_model)

