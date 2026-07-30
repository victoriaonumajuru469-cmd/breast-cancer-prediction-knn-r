######step 2 xeploring and preparing the data###########
getwd()
wbcd <- read.csv(file.choose(), header = TRUE)
head(wbcd)
str(wbcd)
summary(wbcd)
wbcd <-wbcd[-1]
str(wbcd)
table(wbcd$diagnosis)
wbcd$diagnosis <- factor(wbcd$diagnosis, levels = c("B", "M"),
                         labels = c("Benign", "Malignant"))
str(wbcd$diagnosis)
table(wbcd$diagnosis)
round(prop.table(table(wbcd$diagnosis)) * 100, digits = 1)
summary(wbcd[c("radius_mean", "area_mean", "smoothness_mean")])

###### transformation - normalizing numeric data########
normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}
wbcd_n <- as.data.frame(lapply(wbcd[2:31], normalize))
summary(wbcd_n)
##### Data preparation - creating training and test dataset######
wbcd_train <- wbcd_n[1:469, ]
wbcd_test <- wbcd_n[470:569, ]
wbcd_train_labels <- wbcd[1:469, 1]
wbcd_test_labels <- wbcd[470:569, 1]
dim(wbcd_train)
dim(wbcd_test)
##### training a model on the data#####
install.packages("class")
library(class)
wbcd_test_pred <- knn(
  train = wbcd_train,
  test = wbcd_test,
  cl= wbcd_train_labels,
  k = 21
)
names(wbcd)
####step 4 - evaluating model performance####
install.packages("gmodel")
library(gmodels)
CrossTable(
  x = wbcd_test_labels,
  y = wbcd_test_pred,
  prop.chisq = FALSE
)
