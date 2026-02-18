glass <- read.csv("glasstrain.csv", header = T)

attach(glass)
RNGkind(sample.kind = "Rounding")
set.seed(1)

sample(150, 20, FALSE)
test.g <- c(40,56,85,134,30,131,137,95,90,9,29,25,143,53,105,68,97,132,51,102)
train.g <- setdiff(1:150, test.g)
glass.train = glass[-test.g,]
glass.test = glass[test.g,]

glass$Glass <- as.factor(glass$Glass)

library(tree)
tree.glass=tree(Glass~.,glass ,subset=train.g)
summary(tree.glass)
tree.glass
plot(tree.glass)
text(tree.glass ,pretty=0)
#13 terminal nodes

RNGkind(sample.kind = "Rounding")
set.seed(1)
cv.glass=cv.tree(tree.glass)
cv.glass
plot(cv.glass$size ,cv.glass$dev ,type="b")
#4 terminal nodes is best, but the other numbers up to about 8 are not horrible

#Creates a visualization of the tree with 8 terminal nodes
#We chose to do this because if we only used 4 terminal nodes, there were only 3 possibilities for classes that the test set could be assigned to 
prune.glass=prune.tree(tree.glass ,best=8)
plot(prune.glass)
text(prune.glass ,pretty=0)

#If we use the pruned tree with 8 terminal nodes to make predictions on the test set.
RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(prune.glass ,newdata=glass[test.g ,], type = "class")
glass.test=glass[test.g ,"Glass"]
table(Predicted = yhat, Actual = glass.test)
mean(yhat != glass.test)
#Misclassification rate = 0.2

###This code creates a tree with 8 terminal nodes based on the entire training set with “#####” where you can enter your own test set to calculate the MSE
library(tree)
tree.glass=tree(Glass~.,glass)
summary(tree.glass)
tree.glass
plot(tree.glass)
text(tree.glass ,pretty=0)

#Creates a tree with 8 nodes on the ENTIRE data set
RNGkind(sample.kind = "Rounding")
set.seed(1)
prune.glass.final=prune.tree(tree.glass ,best=8)
plot(prune.glass.final)
text(prune.glass.final ,pretty=0)

RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(prune.glass.final ,newdata=######, type = "class")
               table(Predicted = yhat, Actual = #####)
                       mean(yhat != #####)
                              
#Bootstrapping Average - Grace’s Hybrid Approach
# here, we are not using it for prediction, more for estimation.

RNGkind(sample.kind = "Rounding")
set.seed(1)

#lm - house
library(boot)
attach(house)
boot.fn=function(data, index) {
  coef(lm(Price ~ Size + Central.Air + Fireplace + Full.Bath + Bsmt.Bath + Land ,data=data,subset=index))
}

#lm <- lm(Price ~ Size + Central.Air + Fireplace + Full.Bath + Bsmt.Bath + Land ,data = house, subset = train.h)

# plan to get a test set MSE
RNGkind(sample.kind = "Rounding")
set.seed(1)
boots.model <- boot.fn(house.train, train.h) 
boots <- boot(house.train ,boot.fn, 1000)
summary(boots)


boot.coefs <- boots$t
intercept.boot <- boot.coefs[,1]
mean(intercept.boot)
# mean intercept: -3118.027

size.boot <- boot.coefs[,2]
mean(size.boot)
# mean size: 43.13833

centralair.boot <- boot.coefs[,3]
mean(centralair.boot)
# mean centralair: 7649.216

fireplace.boot <- boot.coefs[,4]
mean(fireplace.boot)
# mean fireplace: 16385.19

fullbath.boot <- boot.coefs[,5]
mean(fullbath.boot)
# mean fullbath: 16681.12

bsmtbath.boot <- boot.coefs[,6]
mean(bsmtbath.boot)
# mean bsmtbath: 16022.16

land.boot <- boot.coefs[,7]
mean(land.boot)
# mean land: 3.054841

RNGkind(sample.kind = "Rounding")
set.seed(1)
# Prediction Equation: Price_hat =  -3118.027  + 43.13833(Size) +
# 7649.216(Central.Air) + 16385.19(Fireplace) + 16681.12(Full.Bath) + 16022.16(Bsmt.Bath) + 3.054841(Land)


beta_hat_grace <- c(-3118.027, 43.13833, 7649.216, 16385.19, 16681.12, 16022.16, 3.054841)
X.h1 <- c(1, 1750, 1, 1, 1, 0, 12393)
yhat.h1 <- X.h1 %*% beta_hat_grace 
yhat.h1
(184000- 150948.2)^2
#test set house1 squared error = 1092421483

X.h2 <- c(1, 1834, 1, 0, 2, 0, 10440)
yhat.h2 <- X.h2 %*% beta_hat_grace 
yhat.h2
(179900- 148901.7)^2
#test set house2 squared error = 960894603


X.h3 <- c(1, 720, 0, 0, 1, 0, 7008)
yhat.h3 <- X.h3 %*% beta_hat_grace 
yhat.h3
(77000 - 66031.02)^2
#test set house3 squared error = 120318522

X.h4 <- c(1, 1306, 1, 0, 1, 0, 15660)
yhat.h4 <- X.h4 %*% beta_hat_grace 
yhat.h4
(123500- 125389.8)^2
#test set house4 squared error = 3571344

X.h5 <- c(1, 680, 0, 0, 1, 0, 14840)
yhat.h5 <- X.h5 %*% beta_hat_grace 
yhat.h5
(68500- 88231)^2
#test set house5 squared error = 389312361

X.h6 <- c(1, 1101, 0, 0, 1, 0, 6336)
yhat.h6 <- X.h6 %*% beta_hat_grace 
yhat.h6
(96900 - 80413.87)^2
#test set house6 squared error = 271792482

X.h7 <- c(1, 1387, 1, 0, 1, 1, 5000)
yhat.h7 <- X.h7 %*% beta_hat_grace 
yhat.h7
(119000- 112341.5)^2
#test set house7 squared error = 44335622

X.h8 <- c(1, 1387, 1, 0, 1, 0, 10400)
yhat.h8 <- X.h8 %*% beta_hat_grace 
yhat.h8
(115000- 112815.5)^2
#test set house8 squared error = 4772040

X.h9 <- c(1, 1150, 1, 0, 1, 0, 5900)
yhat.h9 <- X.h9 %*% beta_hat_grace 
yhat.h9
(97500- 88844.95)^2
#test set house8 squared error =74909891

X.h10 <- c(1, 1177, 0, 0, 1, 0, 7218)
yhat.h10 <- X.h10 %*% beta_hat_grace 
yhat.h10
(84900 - 86386.75)^2
#test set house8 squared error = 2210426

(1092421483+ 960894603+ 120318522+ 3571344 +389312361+ 271792482+ 44335622+ 4772040 + 74909891 +2210426)/10
# Overall Boostrapping Frankenstein Approach MSE =  296453877


# Frankenstein: Modified Code to get coefficients based on the entire dataset:
# COEFFICIENTS USING THE WHOLE DATASET:

# Reusing the boots function from above, but instead with all of the house indices
# and the entire house dataset
# running 1000 bootstrap samples
index.h <- c(1:60)
RNGkind(sample.kind = "Rounding")
set.seed(1)
boots.model <- boot.fn(house, index.h) 
boots <- boot(house, boot.fn, 1000)
summary(boots)

#The coefficients for the final model
boot.coefs <- boots$t
intercept.boot <- boot.coefs[,1]
mean(intercept.boot)
# mean intercept: -8104.37

size.boot <- boot.coefs[,2]
mean(size.boot)
# mean size: 47.62728

centralair.boot <- boot.coefs[,3]
mean(centralair.boot)
# mean centralair: 8972.286

fireplace.boot <- boot.coefs[,4]
mean(fireplace.boot)
# mean fireplace: 15084.75

fullbath.boot <- boot.coefs[,5]
mean(fullbath.boot)
# mean fullbath: 16087.17

bsmtbath.boot <- boot.coefs[,6]
mean(bsmtbath.boot)
# mean bsmtbath: 13700.39

land.boot <- boot.coefs[,7]
mean(land.boot)
# mean land: 3.156398

RNGkind(sample.kind = "Rounding")
set.seed(1)
# FINAL Prediction Equation: Price_hat =  -8104.37  + 47.62728(Size) +
# 8972.286(Central.Air) + 15084.75(Fireplace) + 16087.17(Full.Bath) + 13700.39(Bsmt.Bath) + 3.156398(Land)


#FINAL FRANKENSTEIN MODEL TO BE USED BY DR. KOH

beta_hat_frank <- c(-8104.37, 47.62728, 8972.286, 15084.75, 16087.17, 13700.39, 3.156398)


# For Dr. Koh, how to calculate the MSE for each observation in the test set:
#### X.TEST.SET.HOUSE.ONE <- c(1, *, *, *, *, *, *) 
##### * - indicates that you need to enter the appropriate value for TEST.SET.HOUSE.ONE
####### 1, Size, Central.Air, Fireplace, Full.Bath, Bsmt.Bath. Land
###### MATRIX MULTIPLICATION : yhat.TEST.SET.HOUSE.ONE <- X.TEST.SET.HOUSE.ONE %*% beta_hat_frank
####### CALCULATING AN MSE: (TEST.SET.HOUSE.ONE$Price - yhat.TEST.SET.HOUSE.ONE)^2

# Insert the appropriate values for EACH house in the test set
# Follow the steps above to get an MSE for each test set
# Sum all MSEs and divide by the number of test set houses for a final MSE

##########HOUSE PREDICTION (quantitative)
glass <- read.csv("glasstrain.csv", header = T)
house <- read.csv("housetrain.csv", header = T)

attach(house)
RNGkind(sample.kind = "Rounding")
RNGkind(sample.kind = "Rounding")
set.seed(1)

sample(60, 10, FALSE)
test.h <- c(16,22,34,52,12,50,57,36,33,4)
train.h <- c(1,2,3,5,6,7,8,9,10,11,13,14,15,17,18,19,20,21,23,24,25,26,27,28,29,30,31,32,35,37,38,39,40,41,42,43,44,45,46,47,48,49,51,53,54,55,56,58,59,60)

foldnums.h <- c(3,4,5,7,2,8,9,6,10,1,3,4,5,7,2,8,9,6,10,1,3,4,5,7,2,8,9,6,10,1,3,4,  5,  7,  2,  8,  9,  6, 10,  1,  3,  4,  5,  7,  2,  8,  9, 6, 10,  1)


#assigning train and test rows
house.train = house[-test.h,]
house.test = house[test.h,]

Price.test = house$price[test.h]

# Linear Model
#Full linear model using all 14 variables
lm1=lm(Price~. ,data=house.train)
mean((house.test$Price-predict(lm1, house.test))^2)
#MSE=358269723

#Using best subsets method to find a less complex model
library(leaps)
regfit.full=regsubsets (Price~.,data=house ,nvmax=14)
reg.summary=summary(regfit.full)
reg.summary
which.max(reg.summary$adjr2)
coef(regfit.full ,6) ##gives coefficients for line of best fit for given number of variables
#Price= -8930.424664 + 48.585719(Size)+9309.332343(Central.Air)+14705.413447(Fireplace)+14758.666488(Full.Bath)+13796.797931(Bsmt.Bath)+3.252668(Land)
vars <- names(coef(regfit.full, 6))[-1]   # remove intercept
vars
formula6 <- as.formula(
  paste("Price ~", paste(vars, collapse = " + "))
)
lm2 <- lm(formula6, data = house.train)
#Calculating the MSE for the 6 predictor equation
mean((house.test$Price-predict(lm2, house.test))^2)
#MSE=316545139

regfit.best=regsubsets (Price~.,data=house.train, nvmax=14)
test.mat=model.matrix(Price~.,data=house.test) #this creates a matrix of all the predictor variable info
val.errors =rep(NA ,14)
for(i in 1:14){
  coefi=coef(regfit.best,id=i)
  pred=test.mat[,names(coefi)]%*%coefi ##xnew multiplied by beta hat
  val.errors[i]=mean((house.test$Price-pred)^2)
}

val.errors
which.min(val.errors)
coef(regfit.best ,13)
predict.regsubsets =function (object ,newdata ,id,...){
  form=as.formula(object$call [[2]])
  mat=model.matrix(form,newdata)
  coefi=coef(object ,id=id)
  xvars=names(coefi)
  mat[,xvars]%*%coefi
}



k = 10
cv.errors = matrix(NA, nrow = k, ncol = 13)
for (j in 1:k) {
  best.fit = regsubsets(Price ~ ., data = house[foldnums.h != j, ], nvmax = 13)
  nmodels = nrow(summary(best.fit)$which)
  for (i in 1:nmodels) {
    pred = predict(best.fit, house[foldnums.h == j, ], id = i)
    cv.errors[j, i] = mean((house$Price[foldnums.h == j] - pred)^2)
  }
}
summary(best.fit)$which
mean.cv.errors = colMeans(cv.errors, na.rm = TRUE)
best.size = which.min(mean.cv.errors)
best.size
best.fit.full = regsubsets(Price ~ ., data = house, nvmax = 13)
coef(best.fit.full, best.size)
vars2 <- names(coef(best.fit.full, 5))[-1]   # remove intercept
vars2
formula5 <- as.formula(
  paste("Price ~", paste(vars2, collapse = " + "))
)
lm3 <- lm(formula5, data = house.train)

mean((house.test$Price-predict(lm3, house.test))^2)
#MSE=357298918


# KNN 
# using the six variables from the best subsets for a linear model in KNN
## KNN 
# try different variables
# Of the six variables from the best subsets for a linear model, three are quant.:
# Size, full.bath, land
library(class)

# can only use quantitative predictors for KNN 
train.X = cbind(Size[train.h], Full.Bath[train.h],  Land[train.h])
test.X = cbind(Size[test.h], Full.Bath[test.h], Land[test.h])

Price.train = house$Price[train.h]
Price.test = house$Price[test.h]

RNGkind(sample.kind = "Rounding")
set.seed(1)
knn.pred.h = knn(train.X, test.X, Price.train,k=5)
table(knn.pred.h, Price.test)

#mean((Price.test-knn.pred.h)^2)

# clarify the output
knn.pred.prices = cbind(130000, 148000, 107500, 234000, 234000, 121000, 67500,  97000,  104500, 124500)
# 130000 148000 107500 234000 234000 121000 67500  97000  104500 124500

mean((Price.test-knn.pred.prices)^2)
# test set MSE = 4963858000


# Elastic Net - Matias (house)

library(ISLR2)
library(glmnet)
nrow(house)

x=model.matrix(Price~.,house.train)[,-1] #this deletes the intercept column created by model.matrix
y=house.train$Price
nrow(x)
cv0=cv.glmnet(x=x,y=y,alpha=0) #alpha of 0 
cv0$lambda #these are determined by cv.glmnet
cv0$lambda.min #this is NOT the minimum value of lambda. This is the lambda
#which RESULTS in the minimum average MSE over the folds

# 
cv0$cvm #this stays the same because the mse is being calculated using the

#lists the average MSEs over the folds for each value of lambda considered
which.min(cv0$cvm)
#identifies which position on the lambda vector the minimum average MSE over the folds happens
cv0$cvm[which.min(cv0$cvm)]

#MSE = 709137433

# Trees
library(tree)
tree.house=tree(Price~.,house ,subset=train.h)
summary(tree.house)
tree.house
plot(tree.house)
text(tree.house ,pretty=0)

RNGkind(sample.kind = "Rounding")
set.seed(1)
cv.house=cv.tree(tree.house)
cv.house
plot(cv.house$size ,cv.house$dev ,type="b")

prune.house=prune.tree(tree.house ,best=3)
plot(prune.house)
text(prune.house ,pretty=0)

#If we use the pruned tree to make predictions on the test set.
RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(prune.house ,newdata=house[test.h ,])
house.test=house[test.h ,"Price"]
plot(yhat ,house.test)
abline(0,1) #plots the y = x line for comparison
mean((yhat-house.test)^2)
# MSE=744517132

#If we use the original tree with 5 terminal nodes to predict on the test set
RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(tree.house ,newdata=house[test.h ,])
house.test=house[test.h ,"Price"]
plot(yhat ,house.test)
abline(0,1) #plots the y = x line for comparison
mean((yhat-house.test)^2)
#MSE=722105683


#Bootstrapping Average - Grace’s Hybrid Approach
# here, we are not using it for prediction, more for estimation.

RNGkind(sample.kind = "Rounding")
set.seed(1)


#lm - house
library(boot)
attach(house)
boot.fn=function(data, index) {
  coef(lm(Price ~ Size + Central.Air + Fireplace + Full.Bath + Bsmt.Bath + Land ,data=data,subset=index))
}

#lm <- lm(Price ~ Size + Central.Air + Fireplace + Full.Bath + Bsmt.Bath + Land ,data = house, subset = train.h)

# plan to get a test set MSE
RNGkind(sample.kind = "Rounding")
set.seed(1)
boots.model <- boot.fn(house.train, train.h) 
boots <- boot(house.train ,boot.fn, 1000)
summary(boots)


boot.coefs <- boots$t
intercept.boot <- boot.coefs[,1]
mean(intercept.boot)
# mean intercept: -3118.027

size.boot <- boot.coefs[,2]
mean(size.boot)
# mean size: 43.13833

centralair.boot <- boot.coefs[,3]
mean(centralair.boot)
# mean centralair: 7649.216

fireplace.boot <- boot.coefs[,4]
mean(fireplace.boot)
# mean fireplace: 16385.19

fullbath.boot <- boot.coefs[,5]
mean(fullbath.boot)
# mean fullbath: 16681.12

bsmtbath.boot <- boot.coefs[,6]
mean(bsmtbath.boot)
# mean bsmtbath: 16022.16

land.boot <- boot.coefs[,7]
mean(land.boot)
# mean land: 3.054841

RNGkind(sample.kind = "Rounding")
set.seed(1)
# Prediction Equation: Price_hat =  -3118.027  + 43.13833(Size) +
# 7649.216(Central.Air) + 16385.19(Fireplace) + 16681.12(Full.Bath) + 16022.16(Bsmt.Bath) + 3.054841(Land)


beta_hat_grace <- c(-3118.027, 43.13833, 7649.216, 16385.19, 16681.12, 16022.16, 3.054841)
X.h1 <- c(1, 1750, 1, 1, 1, 0, 12393)
yhat.h1 <- X.h1 %*% beta_hat_grace 
yhat.h1
(184000- 150948.2)^2
#test set house1 squared error = 1092421483

X.h2 <- c(1, 1834, 1, 0, 2, 0, 10440)
yhat.h2 <- X.h2 %*% beta_hat_grace 
yhat.h2
(179900- 148901.7)^2
#test set house2 squared error = 960894603


X.h3 <- c(1, 720, 0, 0, 1, 0, 7008)
yhat.h3 <- X.h3 %*% beta_hat_grace 
yhat.h3
(77000 - 66031.02)^2
#test set house3 squared error = 120318522

X.h4 <- c(1, 1306, 1, 0, 1, 0, 15660)
yhat.h4 <- X.h4 %*% beta_hat_grace 
yhat.h4
(123500- 125389.8)^2
#test set house4 squared error = 3571344

X.h5 <- c(1, 680, 0, 0, 1, 0, 14840)
yhat.h5 <- X.h5 %*% beta_hat_grace 
yhat.h5
(68500- 88231)^2
#test set house5 squared error = 389312361

X.h6 <- c(1, 1101, 0, 0, 1, 0, 6336)
yhat.h6 <- X.h6 %*% beta_hat_grace 
yhat.h6
(96900 - 80413.87)^2
#test set house6 squared error = 271792482

X.h7 <- c(1, 1387, 1, 0, 1, 1, 5000)
yhat.h7 <- X.h7 %*% beta_hat_grace 
yhat.h7
(119000- 112341.5)^2
#test set house7 squared error = 44335622

X.h8 <- c(1, 1387, 1, 0, 1, 0, 10400)
yhat.h8 <- X.h8 %*% beta_hat_grace 
yhat.h8
(115000- 112815.5)^2
#test set house8 squared error = 4772040

X.h9 <- c(1, 1150, 1, 0, 1, 0, 5900)
yhat.h9 <- X.h9 %*% beta_hat_grace 
yhat.h9
(97500- 88844.95)^2
#test set house8 squared error =74909891

X.h10 <- c(1, 1177, 0, 0, 1, 0, 7218)
yhat.h10 <- X.h10 %*% beta_hat_grace 
yhat.h10
(84900 - 86386.75)^2
#test set house8 squared error = 2210426

(1092421483+ 960894603+ 120318522+ 3571344 +389312361+ 271792482+ 44335622+ 4772040 + 74909891 +2210426)/10
# Overall Boostrapping Frankenstein Approach MSE =  296453877


# Frankenstein: Modified Code to get coefficients based on the entire dataset:
# COEFFICIENTS USING THE WHOLE DATASET:

# Reusing the boots function from above, but instead with all of the house indices
# and the entire house dataset
# running 1000 bootstrap samples
index.h <- c(1:60)
RNGkind(sample.kind = "Rounding")
set.seed(1)
boots.model <- boot.fn(house, index.h) 
boots <- boot(house, boot.fn, 1000)
summary(boots)

#The coefficients for the final model
boot.coefs <- boots$t
intercept.boot <- boot.coefs[,1]
mean(intercept.boot)
# mean intercept: -8104.37

size.boot <- boot.coefs[,2]
mean(size.boot)
# mean size: 47.62728

centralair.boot <- boot.coefs[,3]
mean(centralair.boot)
# mean centralair: 8972.286

fireplace.boot <- boot.coefs[,4]
mean(fireplace.boot)
# mean fireplace: 15084.75

fullbath.boot <- boot.coefs[,5]
mean(fullbath.boot)
# mean fullbath: 16087.17

bsmtbath.boot <- boot.coefs[,6]
mean(bsmtbath.boot)
# mean bsmtbath: 13700.39

land.boot <- boot.coefs[,7]
mean(land.boot)
# mean land: 3.156398

RNGkind(sample.kind = "Rounding")
set.seed(1)
# FINAL Prediction Equation: Price_hat =  -8104.37  + 47.62728(Size) +
# 8972.286(Central.Air) + 15084.75(Fireplace) + 16087.17(Full.Bath) + 13700.39(Bsmt.Bath) + 3.156398(Land)


#FINAL FRANKENSTEIN MODEL TO BE USED BY DR. KOH

beta_hat_frank <- c(-8104.37, 47.62728, 8972.286, 15084.75, 16087.17, 13700.39, 3.156398)


# For Dr. Koh, how to calculate the MSE for each observation in the test set:
#### X.TEST.SET.HOUSE.ONE <- c(1, *, *, *, *, *, *) 
##### * - indicates that you need to enter the appropriate value for TEST.SET.HOUSE.ONE
####### 1, Size, Central.Air, Fireplace, Full.Bath, Bsmt.Bath. Land
###### MATRIX MULTIPLICATION : yhat.TEST.SET.HOUSE.ONE <- X.TEST.SET.HOUSE.ONE %*% beta_hat_frank
####### CALCULATING AN MSE: (TEST.SET.HOUSE.ONE$Price - yhat.TEST.SET.HOUSE.ONE)^2

# Insert the appropriate values for EACH house in the test set
# Follow the steps above to get an MSE for each test set
# Sum all MSEs and divide by the number of test set houses for a final MSE




# Bagging:

RNGkind(sample.kind = "Rounding")
set.seed(1)
library(randomForest)
# mtry = letting it try at every split, bagging does all of them
bag.house=randomForest(Price~.,data=house ,subset=train.h,
                       mtry=14,importance =TRUE)


bag.house
# used info from 500 trees using BTS
#assigning train and test rows
house.train = house[-test.h,]
house.test = house[test.h,]

yhat.bag.h = predict(bag.house, newdata=house.test)
plot(yhat.bag.h, house.test$Price)
abline(0,1)


mean((yhat.bag.h-house.test$Price)^2)
#MSE = 506931491

# Boosting: 
library(gbm)
boost.house=gbm(Price~.,data=house[train.h ,],distribution=
                  "gaussian",n.trees=5000, interaction.depth=4)#d = 4


# Gives us the same different conclusions. Lstat and rm dominate. Not using node purity.
summary(boost.house)


# as rooms increase, importance of the variable rises with number of rooms 
plot(boost.house ,i="Size")
plot(boost.house ,i="Basement..Total.")


yhat.boost.h=predict(boost.house, newdata=house.test,
                     n.trees=5000)
mean((yhat.boost.h -house.test$Price)^2)
# MSE = 757893367


# Random Forest

RNGkind(sample.kind = "Rounding")
set.seed(1)

house.train = house[-test.h,]
house.test = house[test.h,]

rf.house=randomForest(Price~.,data=house ,subset=train.h ,
                      mtry=5,importance =TRUE)
yhat.rf = predict(rf.house ,newdata=house.test)
mean((yhat.rf-house.test$Price)^2)
#MSE is 603771891 for test set

importance (rf.house)
varImpPlot(rf.house)




##########GLASS PREDICTION (categorical)
test.g <- c(40,56,85,134,30,131,137,95,90,9,29,25,143,53,105,68,97,132,51,102)
train.g <- setdiff(1:150, test.g)
glass.train = glass[-test.g,]
glass.test = glass[test.g,]

attach(glass)
RNGkind(sample.kind = "Rounding")
set.seed(1)

sample(150, 20, FALSE)
test.g <- c(40,56,85,134,30,131,137,95,90,9,29,25,143,53,105,68,97,132,51,102)
train.g <- setdiff(1:150, test.g)

foldnums.g <- c(3 , 4, 5, 7, 2, 8, 9, 6, 10, 1, 3, 4, 5, 7, 2, 8, 9, 6, 10, 
                1, 3, 4, 5, 7, 2, 8, 9, 6, 10, 1, 3, 4,  5,  7,  2,  8,  9,  
                6, 10,  1,  3,  4,  5,   7,  2,  8,  9, 6, 10,  1,  
                3,  4,  5,  7,  2,  8,  9,  6, 10,  1,3 , 4, 5, 7, 2, 8, 9, 6, 10, 1, 3, 4, 5, 7, 2, 8, 9, 6, 10, 
                1, 3, 4, 5, 7, 2, 8, 9, 6, 10, 1, 3, 4,  5,  7,  2,  8,  9,  
                6, 10,  1,  3,  4,  5,   7,  2,  8,  9, 6, 10,  1)

#assigning train and test rows
glass.train = glass[-test.g,]
glass.test = glass[test.g,]

# Log regression - Matias (glass)
library(nnet)
#did a multinomial logistic regression due to the number of variables
model <- multinom(Glass ~ Ref.Index + NA. + Mg + Al + Si + K + Ca + Ba + Fe, 
                  data = glass)
#prediction for both data sets
train_pred <- predict(model, newdata = glass.train)
test_pred <- predict(model, newdata = glass.test)

#train/test confusion matrix
train_conf_matrix <- table(Predicted = train_pred, Actual = glass.train$Glass)

test_conf_matrix <- table(Predicted = test_pred, Actual = glass.test$Glass)

#accuracies for both the training and test sets
train_accuracy <- sum(diag(train_conf_matrix)) / sum(train_conf_matrix)
#misclassification rate: 0.77
test_accuracy <- sum(diag(test_conf_matrix)) / sum(test_conf_matrix)
#misclassification rate: 0.6




# KNN
#KNN 
library(class)

train.X.g = cbind(Ref.Index[train.g], NA.[train.g],  Al[train.g],  Si[train.g],  K[train.g],  Ca[train.g], Ba[train.g],  Fe[train.g])
test.X.g = cbind(Ref.Index[test.g], NA.[test.g],  Al[test.g],  Si[test.g],  K[test.g],  Ca[test.g], Ba[test.g],  Fe[test.g])

Glass.train = glass$Glass[train.g]
Glass.test = glass$Glass[test.g]


RNGkind(sample.kind = "Rounding")
set.seed(1)
nrow(glass)
# four neaerest neighbors
knn.pred.g = knn(train.X.g, test.X.g, Glass.train, k=4)
table(knn.pred.g, Glass.test)


mean(Glass.test!=knn.pred.g)
# Test set misclassification rate = .25



# Elastic Net - Matias (glass)
library(glmnet)

x = model.matrix(Glass ~ ., glass.train)[,-1]
y = glass.train$Glass

#multinomial classification
cv0.g = cv.glmnet(x = x, y = y, alpha = 0, family = "multinomial")

#test data
x_test = model.matrix(Glass ~ ., glass.test)[,-1]

#get predictions
pred_probs <- predict(cv0.g, type = "response", s = cv0.g$lambda.min, newx = x_test)

#extract the probability matrix
pred_probs_matrix <- pred_probs[,,1]

#predicted glass
predicted_classes <- apply(pred_probs_matrix, 1, which.max)

# Create confusion matrix
conf_matrix <- table(Predicted = predicted_classes, Actual = glass.test$Glass)

elastic_acc <- sum(diag(conf_matrix)) / sum(conf_matrix)
# misclassification rate: 0.6


# Trees
glass$Glass <- as.factor(glass$Glass)

library(tree)
tree.glass=tree(Glass~.,glass ,subset=train.g)
summary(tree.glass)
tree.glass
plot(tree.glass)
text(tree.glass ,pretty=0)
#13 terminal nodes

RNGkind(sample.kind = "Rounding")
set.seed(1)
cv.glass=cv.tree(tree.glass)
cv.glass
plot(cv.glass$size ,cv.glass$dev ,type="b")
#4 terminal nodes is best

prune.glass=prune.tree(tree.glass ,best=4)
plot(prune.glass)
text(prune.glass ,pretty=0)

#If we use the pruned tree to make predictions on the test set.
RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(prune.glass ,newdata=glass[test.g ,], type = "class")
glass.test=glass[test.g ,"Glass"]
table(Predicted = yhat, Actual = glass.test)
mean(yhat != glass.test)
#Misclassification rate = 0.2

#If we use the original tree with 5 terminal nodes to predict on the test set
RNGkind(sample.kind = "Rounding")
set.seed(1)
yhat=predict(tree.glass ,newdata=glass[test.g ,], type = "class")
glass.test=glass[test.g ,"Glass"]
table(Predicted = yhat, Actual = glass.test)
mean(yhat != glass.test)
#Misclassification rate = 0.2



# Bagging:

glass$Glass <- as.factor(glass$Glass)
RNGkind(sample.kind = "Rounding")
set.seed(1)
# mtry = letting it try at every split, bagging does all of them
bag.glass=randomForest(Glass~.,data=glass ,subset=train.g,
                       mtry=9,importance =TRUE)


bag.glass
# used info from 500 trees using BTS

glass.train = glass[-test.g,]
glass.test = glass[test.g,]
yhat.bag.g = predict(bag.glass, newdata=glass.test, type="class")


table(yhat.bag.g,glass.test$Glass)

mean(glass.test$Glass!=yhat.bag.g)
#MSE = .25




# Random Forest

RNGkind(sample.kind = "Rounding")
set.seed(1)
rf.glass=randomForest(Glass~.,data=glass ,subset=train.g ,
                      mtry=3,importance =TRUE)
#randomForest with m < p is actually true randomForest
yhat.rf = predict(rf.glass ,newdata=glass[test.g,])
table(Predicted = yhat.rf, Actual = glass.test$Glass)
mean(yhat.rf != glass.test$Glass)
# Misclassification Rate: .25



# LDA 
# using best predictor variables from random forest
library(MASS)
lda.fit = lda(Glass ~ NA. + Al + Mg, data = glass.train)

lda.pred = predict(lda.fit, glass.test)
names(lda.pred)

lda.pred
lda.class = lda.pred$class 
table(lda.class, Glass.test)


mean(glass.test$Glass!=lda.class)
# Mis-classifcation Rate: 0.3

#QDA
# using best predictor variables from random forest
qda.fit= qda(Glass ~ NA. + Al + Mg, data = glass ,subset=train.g)
qda.fit

qda.class=predict(qda.fit, glass.test)$class
table(qda.class, glass.test$Glass)
mean(glass.test$Glass!=qda.class)
# Misclassifcation = 0.4
