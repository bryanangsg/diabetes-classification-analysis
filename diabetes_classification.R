data = read.csv("diabetes-dataset.csv")
head(data)
dim(data)

data$hypertension = as.factor(data$hypertension)
data$heart_disease = as.factor(data$heart_disease)
data$diabetes = as.factor(data$diabetes)

# Some initial observations:
table(data$age) # many of these observations are children 
dim(data[data$age < 18 & data$smoking_history == "No Info",]) # many observations with “No Info” for smoking history are children

# Reclassifying smoking history:
data$smoking_history[which(data$smoking_history == "current")] = "Yes"
data$smoking_history[which(data$smoking_history == "ever")] = "Yes"
data$smoking_history[which(data$smoking_history == "former")] = "Yes"
data$smoking_history[which(data$smoking_history == "never")] = "No"
data$smoking_history[which(data$smoking_history == "not current")] = "No Info"

# Exploring dataset:
summary(data$age)
summary(data$bmi)
summary(data$HbA1c_level)
summary(data$blood_glucose_level)

table(data$gender)
table(data$hypertension)
table(data$heart_disease)
table(data$smoking_history)
table(data$diabetes)
prop.table(table(data$diabetes)) # 8.5% have diabetes


##### Part I #####

tab1 = table(data$gender, data$diabetes); tab1
barplot(tab1,
        beside = TRUE,
        col = c("lightblue", "lightcoral", "lightgreen"),
        legend.text = rownames(tab1),
        args.legend = list(title = "Gender", x = "topright"),
        xlab = "Diabetes (0 = No, 1 = Yes)",
        ylab = "Count",
        main = "Distribution of Gender by Diabetes Status",
        names.arg = c("No Diabetes", "Diabetes"))
tab1 = prop.table(tab1, 1); tab1
tab1[4]/tab1[1] # P(diabetes|gender = Female)
tab1[5]/tab1[2] # P(diabetes|gender = Male)
tab1[6]/tab1[3] # P(diabetes|gender = Other)
OR1 = (tab1[5]/(1-tab1[5]))/(tab1[4]/(1-tab1[4])); OR1 # 1.31
# the odds of having diabetes among males is 1.31 times the odds of having diabetes among females

boxplot(data$age ~ data$diabetes, xlab="Diabetes", ylab="Age", col="purple")
# median age of those with diabetes is significantly higher than those without diabetes
# presence of many outliers in the group of people with diabetes

tab2 = table(data$hypertension, data$diabetes); tab2
barplot(tab2,
        beside = TRUE,
        col = c("lightblue", "lightcoral"),
        legend.text = c("No", "Yes"),
        args.legend = list(title = "Hypertension", x = "topright"),
        xlab = "Diabetes (0 = No, 1 = Yes)",
        ylab = "Count",
        main = "Distribution of Hypertension by Diabetes Status",
        names.arg = c("No Diabetes", "Diabetes"))
tab2 = prop.table(tab2, 1); tab2
tab2[3]/tab2[1] # P(diabetes|hypertension = 0)
tab2[4]/tab2[2] # P(diabetes|hypertension = 1)
OR2 = (tab2[4]/(1-tab2[4]))/(tab2[3]/(1-tab2[3])); OR2 # 5.20
# the odds of having diabetes among those with hypertension is 5.20 times the odds of having diabetes among those without hypertension

tab3 = table(data$heart_disease, data$diabetes); tab3
barplot(tab3,
        beside = TRUE,
        col = c("lightblue", "lightcoral"),
        legend.text = c("No", "Yes"),
        args.legend = list(title = "Heart Disease", x = "topright"),
        xlab = "Diabetes (0 = No, 1 = Yes)",
        ylab = "Count",
        main = "Distribution of Heart Disease by Diabetes Status",
        names.arg = c("No Diabetes", "Diabetes"))
tab3 = prop.table(tab3, 1); tab3
tab3[3]/tab3[1] # P(diabetes|heart_disease = 0)
tab3[4]/tab3[2] # P(diabetes|heart_disease = 1)
OR3 = (tab3[4]/(1-tab3[4]))/(tab3[3]/(1-tab3[3])); OR3 # 5.82
# the odds of having diabetes among those with heart disease is 5.82 times the odds of having diabetes among those without heart disease

tab4 = table(data$smoking_history, data$diabetes); tab4
barplot(tab4,
        beside = TRUE,
        col = c("lightblue", "lightcoral", "lightgreen"),
        legend.text = c("No", "No Info", "Yes"),
        args.legend = list(title = "Smoking History", x = "topright"),
        xlab = "Diabetes (0 = No, 1 = Yes)",
        ylab = "Count",
        main = "Distribution of Smoking History by Diabetes Status",
        names.arg = c("No Diabetes", "Diabetes"))
tab4 = prop.table(tab4, 1); tab4
tab4[4]/tab4[1] # P(diabetes|smoking_history = No)
tab4[5]/tab4[2] # P(diabetes|smoking_history = No Info)
tab4[6]/tab4[3] # P(diabetes|smoking_history = Yes)
OR4 = (tab4[6]/(1-tab4[6]))/(tab4[4]/(1-tab4[4])); OR4 # 1.45
# the odds of having diabetes among those with smoking history is 1.45 times the odds of having diabetes among those without smoking history

boxplot(data$bmi ~ data$diabetes, xlab="Diabetes", ylab="BMI", col="yellow")
# median bmi of those with diabetes is slightly higher than those without diabetes
# presence of many outliers in both groups of people with and without diabetes

boxplot(data$HbA1c_level ~ data$diabetes, xlab="Diabetes", ylab="HbA1c level", col="red")
# median HbA1c level of those with diabetes is significantly higher than those without diabetes
# no outliers are present in both groups of people with and without diabetes

boxplot(data$blood_glucose_level ~ data$diabetes, xlab="Diabetes", ylab="Blood glucose level", col="pink")
# median blood glucose level of those with diabetes is significantly higher than those without diabetes
# no outliers are present in both groups of people with and without diabetes


##### Part II #####

### Using G-mean to obtain a suitable threshold δ from a LR model:

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

M = glm(diabetes ~., data = train.set, family = binomial)
summary(M)

library(ROCR)
score = predict(M, newdata = test.set, type = "response")
pred = prediction(score, test.set$diabetes)
perf = performance(pred, "tpr", "fpr")
tpr = perf@y.values[[1]]
fpr = perf@x.values[[1]]
tnr = 1-fpr
gmean = sqrt(tpr*tnr)
thresholds = perf@alpha.values[[1]]
best_threshold = thresholds[which.max(gmean)]
best_threshold # 0.102
# hence a suitable threshold to use is 0.1


# KNN

data.KNN = data
data.KNN$Male = ifelse(data.KNN$gender == "Male", 1, 0)
data.KNN$Female = ifelse(data.KNN$gender == "Female", 1, 0)
data.KNN$Other = ifelse(data.KNN$gender == "Other", 1, 0)

data.KNN$Yes = ifelse(data.KNN$smoking_history == "Yes", 1, 0)
data.KNN$No = ifelse(data.KNN$smoking_history == "No", 1, 0)
data.KNN$No_Info = ifelse(data.KNN$smoking_history == "No Info", 1, 0)

data.KNN = data.KNN[,-c(1,5)]

data.KNN$hypertension = as.numeric(data.KNN$hypertension)
data.KNN$heart_disease = as.numeric(data.KNN$heart_disease)
data.KNN[,-7] = scale(data.KNN[,-7])

library(class)

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data.KNN[-index,]
test.set = data.KNN[index,]

tpr = numeric(317)
for(i in 1:317){
  train.x = train.set[,c(1,2,3,4,5,6,8,9,10,11,12,13)]
  test.x = test.set[,c(1,2,3,4,5,6,8,9,10,11,12,13)]
  train.y = train.set[,7]
  test.y = test.set[,7]
  knn.pred = knn(train.x, test.x, train.y, k=i, prob=TRUE)
  
  prob = ifelse(knn.pred == 1, attr(knn.pred, "prob"), 1 - attr(knn.pred, "prob"))
  pred = ifelse(prob > 0.1, 1, 0)
  
  confusion.matrix = table(test.y, pred)
  tpr[i] = confusion.matrix[2,2] / sum(confusion.matrix[2,])
}
tpr
# [1] 0.6811254 0.7502931 0.7942556 0.8229777 0.8464244 0.8657679 0.8774912 0.8868699 0.8956624 0.8177022
# [11] 0.8288394 0.8417351 0.8546307 0.8704572 0.8792497 0.8851114 0.8921454 0.9009379 0.9091442 0.8599062
# [21] 0.8657679 0.8739742 0.8804220 0.8862837 0.8944900 0.8974209 0.9026964 0.9056272 0.9079719 0.8763189
# [31] 0.8798359 0.8839390 0.8856975 0.8898007 0.8962485 0.8980070 0.9003517 0.9056272 0.9085580 0.8769050
# [41] 0.8827667 0.8851114 0.8880422 0.8939039 0.8980070 0.8997655 0.9032825 0.9038687 0.9079719 0.8856975
# [51] 0.8892145 0.8921454 0.8933177 0.8956624 0.8985932 0.9021102 0.9050410 0.9067995 0.9067995 0.8868699
# [61] 0.8898007 0.8927315 0.8944900 0.8974209 0.8980070 0.9003517 0.9026964 0.9038687 0.9026964 0.8874560
# [71] 0.8898007 0.8939039 0.8950762 0.8956624 0.8980070 0.8997655 0.9021102 0.9032825 0.9050410 0.8921454
# [81] 0.8921454 0.8933177 0.8950762 0.8962485 0.8968347 0.8980070 0.8997655 0.8997655 0.9021102 0.8903869
# [91] 0.8909730 0.8915592 0.8939039 0.8956624 0.8974209 0.8980070 0.8985932 0.8991794 0.8997655 0.8950762
# [101] 0.8956624 0.8974209 0.8980070 0.8985932 0.8991794 0.9003517 0.9015240 0.9026964 0.9015240 0.8939039
# [111] 0.8950762 0.8974209 0.8985932 0.8991794 0.9015240 0.9021102 0.9026964 0.9050410 0.9056272 0.8968347
# [121] 0.8974209 0.8985932 0.8991794 0.9015240 0.9032825 0.9062134 0.9062134 0.9073857 0.9050410 0.8962485
# [131] 0.8991794 0.9003517 0.9003517 0.9009379 0.9026964 0.9038687 0.9050410 0.9056272 0.9050410 0.8956624
# [141] 0.8980070 0.8980070 0.8997655 0.9009379 0.9003517 0.9003517 0.9003517 0.9003517 0.9009379 0.8944900
# [151] 0.8962485 0.8962485 0.8968347 0.8974209 0.8997655 0.9009379 0.9026964 0.9026964 0.9009379 0.8933177
# [161] 0.8950762 0.8956624 0.8974209 0.8991794 0.9009379 0.9021102 0.9026964 0.9032825 0.9026964 0.8956624
# [171] 0.8974209 0.8980070 0.8980070 0.8980070 0.8980070 0.8985932 0.8991794 0.8991794 0.8997655 0.8950762
# [181] 0.8950762 0.8962485 0.8974209 0.8974209 0.8980070 0.8997655 0.9003517 0.9009379 0.9009379 0.8921454
# [191] 0.8927315 0.8939039 0.8956624 0.8968347 0.8980070 0.8980070 0.8985932 0.8991794 0.8991794 0.8933177
# [201] 0.8939039 0.8956624 0.8956624 0.8962485 0.8962485 0.8968347 0.8968347 0.8968347 0.8968347 0.8909730
# [211] 0.8909730 0.8915592 0.8921454 0.8927315 0.8933177 0.8939039 0.8939039 0.8944900 0.8950762 0.8903869
# [221] 0.8915592 0.8921454 0.8927315 0.8927315 0.8927315 0.8933177 0.8933177 0.8939039 0.8927315 0.8898007
# [231] 0.8903869 0.8903869 0.8921454 0.8921454 0.8927315 0.8927315 0.8933177 0.8950762 0.8944900 0.8903869
# [241] 0.8909730 0.8921454 0.8921454 0.8927315 0.8927315 0.8927315 0.8939039 0.8933177 0.8927315 0.8886284
# [251] 0.8898007 0.8898007 0.8903869 0.8903869 0.8903869 0.8903869 0.8909730 0.8915592 0.8909730 0.8892145
# [261] 0.8892145 0.8892145 0.8898007 0.8898007 0.8903869 0.8909730 0.8909730 0.8927315 0.8933177 0.8903869
# [271] 0.8903869 0.8909730 0.8909730 0.8915592 0.8921454 0.8927315 0.8944900 0.8950762 0.8944900 0.8892145
# [281] 0.8903869 0.8909730 0.8915592 0.8915592 0.8933177 0.8950762 0.8962485 0.8962485 0.8962485 0.8903869
# [291] 0.8903869 0.8909730 0.8921454 0.8921454 0.8927315 0.8939039 0.8944900 0.8950762 0.8944900 0.8892145
# [301] 0.8892145 0.8903869 0.8909730 0.8909730 0.8921454 0.8921454 0.8927315 0.8927315 0.8927315 0.8898007
# [311] 0.8898007 0.8898007 0.8898007 0.8903869 0.8909730 0.8921454 0.8927315
which(tpr %in% sort(tpr)[317])
# best k = 19


# Decision Tree

library("rpart")
library("rpart.plot")

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

# fit <- rpart(diabetes ~ .,
#              method="class",
#              data=train.set,
#              control=rpart.control(cp=1),
#              parms=list(split='information'))
# rpart.plot(fit, type=4, extra=2, varlen=0, faclen=0, clip.right.labs=FALSE)
# when cp = 1, there is no branch
# we need to decrease the value of cp to make the tree more complex
# hence we consider the following values of cp: 0.000001, 0.00001, 0.0001, 0.001, 0.01, 0.1

tpr = numeric(6)
s=1
for(k in -6:-1){
  fit <- rpart(diabetes ~ .,
              method="class",
              data=train.set,
              control=rpart.control(cp=10^k),
              parms=list(split='information'))

  prob = predict(fit, newdata = test.set[,-9], type = "prob")
  
  pred = ifelse(prob[,2] > 0.1, 1, 0)
  
  confusion.matrix = table(test.set[,9], pred)
  tpr[s] = confusion.matrix[2,2] / sum(confusion.matrix[2,])
  s = s+1
}
tpr
# 0.8534584 0.8534584 0.8458382 0.6740914 0.6740914 0.6740914
# cp=0.000001 and cp=0.00001 gives the same highest tpr
# hence we shall choose the simpler tree to reduce the risk of overfitting
# choose cp=0.00001


# Logistic Regression

# when ALL input variables are used:
set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

M = glm(diabetes ~., data = train.set, family = binomial)
summary(M) # all regressors are significant

prob = predict(M, newdata = test.set, type = "response")

pred.class = ifelse(prob > 0.1, 1, 0)

confusion.matrix = table(test.set[,9], pred.class)
tpr = confusion.matrix[2,2] / sum(confusion.matrix[2,])
tpr # 0.852

# TRY to drop some regressors, such as gender, smoking history and BMI which have only moderate association as determined in Part I:
set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

M = glm(diabetes ~ age + hypertension + heart_disease + HbA1c_level + blood_glucose_level, data = train.set, family = binomial)
summary(M)

prob = predict(M, newdata = test.set, type = "response")

pred.class = ifelse(prob > 0.1, 1, 0)

confusion.matrix = table(test.set[,9], pred.class)
tpr = confusion.matrix[2,2] / sum(confusion.matrix[2,])
tpr # 0.830
# HOWEVER, in this case, a lower tpr was obtained
# hence we shall keep all regressors for a higher tpr


### COMPARING THE THREE MODELS

# KNN (use k=19)

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data.KNN[-index,]
test.set = data.KNN[index,]

train.x = train.set[,c(1,2,3,4,5,6,8,9,10,11,12,13)]
test.x = test.set[,c(1,2,3,4,5,6,8,9,10,11,12,13)]
train.y = train.set[,7]
test.y = test.set[,7]
knn.pred = knn(train.x, test.x, train.y, k=19, prob=TRUE)

prob = ifelse(knn.pred == 1, attr(knn.pred, "prob"), 1 - attr(knn.pred, "prob"))
pred = ifelse(prob > 0.1, 1, 0)

confusion.matrix = table(test.y, pred)
tpr = confusion.matrix[2,2] / sum(confusion.matrix[2,])
tpr # 0.909
acc = sum(diag(confusion.matrix))/sum(confusion.matrix)
acc # 0.887

library(ROCR)
pred_knn = prediction(prob, test.set$diabetes)
perf_knn = performance(pred_knn, "tpr", "fpr")
auc_knn = performance(pred_knn, "auc")@y.values[[1]]
auc_knn # 0.953


# Decision Tree (use cp=10^-5)

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

fit <- rpart(diabetes ~ .,
             method="class",
             data=train.set,
             control=rpart.control(cp=10^-5),
             parms=list(split='information'))

# rpart.plot(fit, type=4, extra=2, varlen=0, faclen=0, clip.right.labs=FALSE)
# tree is too complex to visualise
# however its performance can still be evaluated using metrics

prob = predict(fit, newdata = test.set[,-9], type = "prob")

pred = ifelse(prob[,2] > 0.1, 1, 0)

confusion.matrix = table(test.set[,9], pred)
tpr = confusion.matrix[2,2] / sum(confusion.matrix[2,])
tpr # 0.853
acc = sum(diag(confusion.matrix))/sum(confusion.matrix)
acc # 0.931

library(ROCR)
score = prob[,2]
pred_dt = prediction(score, test.set$diabetes)
perf_dt = performance(pred_dt, "tpr", "fpr")
auc_dt = performance(pred_dt, "auc")@y.values[[1]]
auc_dt # 0.964


# Logistic Regression (use all input variables)

set.seed(304)
n = dim(data)[1]
index = sample(n, 0.2*n)
train.set = data[-index,]
test.set = data[index,]

M = glm(diabetes ~., data = train.set, family = binomial)
prob = predict(M, newdata = test.set, type = "response")

pred.class = ifelse(prob > 0.1, 1, 0)

confusion.matrix = table(test.set[,9], pred.class)
tpr = confusion.matrix[2,2] / sum(confusion.matrix[2,])
tpr # 0.852
acc = sum(diag(confusion.matrix))/sum(confusion.matrix)
acc # 0.904

library(ROCR)
pred_lr = prediction(prob, test.set$diabetes)
perf_lr = performance(pred_lr, "tpr", "fpr")
plot(perf_knn, col="blue")
plot(perf_dt, add=TRUE, col="red")
plot(perf_lr, add=TRUE, col="green")
legend("bottomright", c("KNN","Decision Tree","Logistic Regression"), col=c("blue","red","green"), lty=1)
auc_lr = performance(pred_lr, measure = "auc")@y.values[[1]]
auc_lr # 0.962


##### Part III #####

# KNN has the highest TPR, while Decision Tree has the highest accuracy and AUC
# KNN seems to be the best classifer as it has the highest TPR,
# which is the most critical metric in the context of diabetes
# cost of a false negative in this scenario is extremely high
# not detecting diabetes in a diabetic individual could result in serious health complications
# maximising TPR will minimise FNR at the same time
# since they are the complement of each other
