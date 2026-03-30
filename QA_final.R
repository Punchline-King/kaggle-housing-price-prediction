

final_data = read.csv("C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\train.csv")
# 清除資料
# 只須改clear 1中的資料名稱

clear_1 = subset( final_data, MSZoning != "C"& MSZoning != "FV")
clear_2 = subset( clear_1 , HouseStyle == "1Story" | HouseStyle == "1.5Fin" | HouseStyle == "2Story")
clear_3 = subset( clear_2 , Foundation == "BrkTil" | Foundation == "CBlock" | Foundation == "PConc")
clear_4 = subset( clear_3 , GarageType != "NA")
final_data = subset( clear_4, Condition1 == "Norm")
attach(final_data)
# 控制變數
final_data$RL = ifelse(final_data$MSZoning == "RL" ,1, 0)
final_data
final_data$otherArea_ln = log(final_data$LotArea-final_data$GrLivArea)

final_data$"1S" = ifelse(final_data$HouseStyle == "1Story" ,1, 0)
final_data$"1.5S" = ifelse(final_data$HouseStyle == "1.5Fin",1, 0)

final_data$houseage <- final_data$YrSold - final_data$YearBuilt

final_data$F_con = ifelse(final_data$Foundation == "PConc" ,1, 0)
final_data$F_block = ifelse(final_data$Foundation == "CBlock" ,1, 0)

final_data$GrLivArea_ln =log(final_data$GrLivArea)
#final_data =final_data[,-47]

#final_data$TotRmsAbvGrd

final_data$Yr_2006 = ifelse(final_data$YrSold == "2006" ,1, 0)
final_data$Yr_2007 = ifelse(final_data$YrSold == "2007" ,1, 0)
final_data$Yr_2008 = ifelse(final_data$YrSold == "2008" ,1, 0)
final_data$Yr_2009 = ifelse(final_data$YrSold == "2009" ,1, 0)

# 解釋變數

final_data$Slope_g = ifelse(final_data$LandSlope == "Gtl" ,1, 0)

final_data$Type_1Fam = ifelse(final_data$BldgType == "1Fam" ,1, 0)

final_data$Shape_R = ifelse(final_data$LotShape == "Reg" ,1, 0)

final_data$Mas = ifelse(final_data$MasVnrType != "None" ,1, 0)

final_data$air_Y = ifelse(final_data$CentralAir == "Y" ,1, 0)

final_data$Heat_Ex = ifelse(final_data$HeatingQC == "Ex" ,1, 0)

#final_data$FullBath
#final_data$HalfBath
#final_data$BedroomAbvGr

final_data$Kit_Gd = ifelse(final_data$KitchenQual == "Gd"|final_data$KitchenQual == "Ex" ,1, 0)

final_data$F_place = ifelse(final_data$Fireplaces != "0" ,1, 0)

final_data$Garage_A = ifelse(final_data$GarageType == "Attchd" ,1, 0)
#final_data$GarageCars

final_data$Wood = ifelse(final_data$WoodDeckSF != "0" ,1, 0)

final_data$Open = ifelse(final_data$OpenPorchSF != "0" ,1, 0)

final_data$SC_n = ifelse(final_data$SaleCondition == "Normal" ,1, 0)

final_data$ST_n = ifelse(final_data$SaleType == "WD" ,1, 0)

#被解釋變數

final_data$SalePrice_ln = log(final_data$SalePrice)
#final_data = final_data[,-81]
final_data


#data cleaning
final_data$Exter_Gd = ifelse(final_data$ExterQual == "Gd"|final_data$ExterQual == "Ex" ,1, 0)
data1=final_data[,c("SalePrice_ln","RL","otherArea_ln","houseage","F_con","F_block","GrLivArea_ln","TotRmsAbvGrd","Yr_2006","Yr_2007","Yr_2008","Yr_2009","Slope_g","Type_1Fam","Shape_R","Mas","air_Y","Heat_Ex","FullBath","HalfBath","BedroomAbvGr","Kit_Gd","F_place","Garage_A","GarageCars","Wood","Open","ST_n","SC_n","Exter_Gd")]
#final_data
#data1
data1 = na.omit(data1)
write.csv(data1,"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\data1.csv", row.names=FALSE)

# 控制變數單一回歸-----------------------------------------------------------------------------------
summary(lm(final_data$SalePrice_ln~final_data$LandContour))
final_data$lotdum = ifelse(final_data$LotConfig == "Inside" ,1, 0)
summary(lm(final_data$SalePrice_ln~final_data$RL))

summary(lm(final_data$SalePrice_ln~final_data$otherArea_ln))
summary(lm(final_data$SalePrice_ln~log(final_data$LotArea)))
summary(lm(final_data$SalePrice_ln~final_data$"1S"+final_data$"1.5S"))

summary(lm(final_data$SalePrice_ln~final_data$houseage))

summary(lm(final_data$SalePrice_ln~final_data$F_con+final_data$F_block))

summary(lm(final_data$SalePrice_ln~final_data$GrLivArea_ln))

summary(lm(final_data$SalePrice_ln~final_data$TotRmsAbvGrd))

summary(lm(final_data$SalePrice_ln~final_data$Yr_2006 + final_data$Yr_2007 + final_data$Yr_2008+ final_data$Yr_2009))

#控制變數全部模型回歸

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$F_con + final_data$F_block+ final_data$GrLivArea_ln+final_data$TotRmsAbvGrd))

#測試地基被誰解釋

library(MASS)
summary(lm(final_data$F_con~final_data$houseage+final_data$RL+final_data$GrLivArea_ln+final_data$otherArea_ln))

summary(glm(final_data$F_con ~final_data$houseage+final_data$RL+final_data$GrLivArea_ln+final_data$otherArea_ln, data =final_data , family = binomial(link = "probit")))

#單一解釋變數多元回歸

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Slope_g))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Type_1Fam))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Shape_R))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$air_Y))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Heat_Ex))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$FullBath))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$HalfBath))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$BedroomAbvGr))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Kit_Gd))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$F_place))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Garage_A))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$GarageCars))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Wood))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Open))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$SC_n))

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$ST_n))

#全部有效解釋變數多元回歸

summary(lm(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n))
model_OLS = lm(SalePrice_ln~RL +   otherArea_ln +  houseage +  GrLivArea_ln+ Mas +   air_Y +  Heat_Ex+  HalfBath+  BedroomAbvGr +   Kit_Gd+  F_place +   GarageCars +  Wood+ ST_n+ Exter_Gd, data = data1)

##-------------------------------------------------------------------------------------------------
##best subset all data??
#.libPaths("C:/R-4.2.3/library")
#install.packages("caret",lib = "C:/R-4.2.3/library")
library(olsrr)
library(leaps)
#write.csv(data1, "C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\final.csv", row.names=FALSE)
#data1 = read.csv("C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\data1.csv")


#data1 =  final_data
#data1 = subset(data1, select = -c(Alley))
#sapply(lapply(data1, unique), length)
#summary(data1)
#best.fit = regsubsets( SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n,data1,nvmax=25)
data1$Exter_Gd
data1
best.fit = regsubsets(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd,data1,nvmax=29)
#SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n
summary.fit = summary(best.fit) 
summary.fit   # Note that the "*" represents which variable is chosen in which model. 
# For example, for the "best one variable" model, the model chooses "non_workforce".
windows()
plot(summary.fit$bic, xlab = "Number of Variables", ylab = "BIC", type = "l", cex.lab=1.3)
a=which.min(summary.fit$bic)
points(a,summary.fit$bic[a], col="red", cex=3, pch=20)
which.min(summary.fit$bic) # As we can see, the smallest BIC corresponds to the model with 8 variables.

plot(summary.fit$cp, xlab = "Number of Variables", ylab = "Cp", type = "l")
b=which.min(summary.fit$cp)
b
points(b,summary.fit$cp[b], col="red", cex=2, pch=20)
which.min(summary.fit$cp) # The smallest Cp also corresponds to the model with 8 variables.

coef(best.fit,12)
coef(best.fit,24)

##test
#summary(lm(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+ST_n+SC_n))
summary(lm(SalePrice_ln~RL+otherArea_ln+houseage+GrLivArea_ln+Mas+air_Y+Heat_Ex+BedroomAbvGr+Kit_Gd+F_place+GarageCars+Exter_Gd,data = data1))
summary(lm(SalePrice_ln~RL + otherArea_ln + houseage + GrLivArea_ln+ Mas + air_Y + Heat_Ex+HalfBath+BedroomAbvGr + Kit_Gd+F_place + GarageCars + Wood+ Exter_Gd , data = data1))
summary(lm(SalePrice_ln~RL + otherArea_ln + houseage + GrLivArea_ln+TotRmsAbvGrd+ Yr_2006+ Yr_2009+Slope_g+Type_1Fam+Shape_R+ Mas + air_Y + Heat_Ex+FullBath+HalfBath+BedroomAbvGr + Kit_Gd+F_place +Garage_A+ GarageCars + Wood+ST_n+SC_n+ Exter_Gd , data = data1))

#data1$Exter_Gd

model_Best = lm(SalePrice_ln~RL+otherArea_ln+houseage+GrLivArea_ln+Mas+air_Y+Heat_Ex+BedroomAbvGr+Kit_Gd+F_place+GarageCars+Exter_Gd,data = data1) 

#m = data11$SalePrice_ln~data11$RL+data11$otherArea_ln+data11$houseage+data11$GrLivArea_ln+data11$Mas+data11$air_Y+data11$Heat_Ex+data11$BedroomAbvGr+data11$Kit_Gd+data11$F_place+data11$GarageCars
data11=final_data[,c("SalePrice_ln","RL","otherArea_ln","houseage","GrLivArea_ln","Mas","air_Y","Heat_Ex","BedroomAbvGr","Kit_Gd","F_place","GarageCars")]
data11 = na.omit(data11)
data11
#summary(lm(SalePrice_ln~ST_n))
#------------------------------------------------
install.packages("tibble")
library("caret") #specify the cross-validation method 
ctrl <- trainControl(method = "cv", number = 5) 
#fit a regression model and use k-fold CV to evaluate performance 
model2 <- train(SalePrice_ln~RL+otherArea_ln+houseage+GrLivArea_ln+Mas+air_Y+Heat_Ex+BedroomAbvGr+Kit_Gd+F_place+GarageCars, data = data11, method = "lm", trControl = ctrl) #view summary of k-fold CV 
print(model2)
## test variable 不能有NA
#a = predict(model2,newdata = )
#length(a)

###----------------------------------------------------------------------------------------------
####forward and backward
forward.fit = regsubsets(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd,data1,nvmax=29,method = "forward")

#forward.fit = regsubsets(data1$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n,data1,nvmax=25,method = "forward") # The codes are the same, except we now pass-in the code "method = "forward" "
summary(forward.fit)
#which.min(summary(forward.fit)$bic) # Forward stepwise picks the model with 9 variables
#coef(forward.fit,12) #Forward method selects "unemploy_ppl" in the 5th round, which is not selected by other methods.
summary(lm(SalePrice_ln~RL+otherArea_ln+houseage+GrLivArea_ln+Mas+air_Y+Heat_Ex+BedroomAbvGr+Kit_Gd+F_place+GarageCars,data = final_data))

windows()
plot(forward.fit$bic, xlab = "Number of Variables", ylab = "BIC", type = "l", cex.lab=1.3,xlim = c(0,30), ylim = c(-10000,0))
a=which.min(forward.fit$bic)
points(a,forward.fit$bic[a], col="red", cex=3, pch=20)




###which.min(summary(forward.fit)$cp)
backward.fit = regsubsets(SalePrice_ln~ Exter_Gd+RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,data1,nvmax=28,method = "backward")

#backward.fit = regsubsets(data1$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n,data1,nvmax=25,method = "backward")
summary(backward.fit)
which.min(summary(backward.fit)$bic)
coef(backward.fit,12) # Note taht it's exactly the same as best subset.

###which.min(summary(forward.fit)$cp)

summary(lm(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd,final_data))
###------------------------------------------------------------------------------------------

###desicion tree

library(MASS)
library(tree)
#aa = data1[,-3:-4] ## 1s & 1.5s will cause prob
tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd,data1)

#tree.house = tree(final_data$SalePrice_ln ~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n,data1) # "medv" is the median value of owner-occupied homes in $1000s.
summary(tree.house) 
# Note that it uses 4 variables in constructing the tree.
# For regression trees, the deviance refers to the sum of squared errors and = 2555 for this tree.

windows()
plot(tree.house)
text(tree.house,pretty=0,col=1,cex = 1.25)

# ## Tree pruning
# set.seed(1)
cv.house=cv.tree(tree.house, K=100) 
cv.house
plot(cv.house$size,cv.house$dev,type='b') # Here we see that the most complex tree is chosen. Therefore pruning is not necessary.
cv.house$size
# 
# 
# # Evaluate the tree 
prune.house=prune.tree(tree.house,best=10) # Here we construct a pruned tree with 5 terminal nodes.
plot(prune.house)
# 
# yhat = predict(tree.boston,newdata=Boston[-train,]) # Fitted value for the unpruned tree on testing data.
# yhat.prune = predict(prune.boston,newdata=Boston[-train,])  # Fitted value for the pruned tree on testing data.
# 
# boston.test=Boston[-train,"medv"]
# 
# plot(yhat,boston.test)
# abline(0,1) # If predictions were perfect, all the data would be right on this line
# mean((yhat-boston.test)^2) # Estimated testing MSE for the unpruned tree = 35.28688
# 
# plot(yhat.prune,boston.test)
# abline(0,1)
# mean((yhat.prune-boston.test)^2) # Estimated testing MSE for the pruned tree = 35.90102, which shows that it is indeed worse than the full tree.
#data1
#test1
#k fold
#1
# test1 = data1[1:199,]
# validation1 = data1[200:995,]
# tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation1)
# yhat = predict(tree.house,newdata=test1)
# house.test=test1[,"SalePrice_ln"]
# mean((yhat-house.test)^2)
# #2
# test2 = data1[200:398,]
# validation2 = data1[c(1:199,399:995),]
# tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation2)
# yhat = predict(tree.house,newdata=test2)
# house.test=test2[,"SalePrice_ln"]
# mean((yhat-house.test)^2)
# #3
# test3 = data1[399:597,]
# validation3 = data1[c(1:398,598:995),]
# tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation3)
# yhat = predict(tree.house,newdata=test3)
# house.test=test3[,"SalePrice_ln"]
# mean((yhat-house.test)^2)
# #4
# test4 = data1[598:796,]
# validation4 = data1[c(1:597,796:995),]
# tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation4)
# yhat = predict(tree.house,newdata=test4)
# house.test=test4[,"SalePrice_ln"]
# mean((yhat-house.test)^2)
# #5
# test5 = data1[797:995,]
# validation5 = data1[1:796,]
# tree.house = tree(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation5)
# yhat = predict(tree.house,newdata=test5)
# house.test=test5[,"SalePrice_ln"]
# mean((yhat-house.test)^2)
#---------------------------------------------------
library("caret") #specify the cross-validation method 
ctrl <- trainControl(method = "cv", number = 5) 
set.seed(1)
#fit a regression model and use k-fold CV to evaluate performance 
model2 <- train(SalePrice_ln~., data = data1, method = "rf", trControl = ctrl) #view summary of k-fold CV 
min(model2$resample[1])
mean(unlist(model2$resample[1]))
print(model2)
qqm = c()
qqr = c()
qqqm = c()
qqqr = c()
treem = c()
treer = c()
form = c()
forr = c()
model2 <- train(SalePrice_ln~RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd, data = data1, method = "lm", trControl = ctrl) #view summary of k-fold CV 
print(model2)
model2$resample[2]
library("rpart")
for (i in 1:10) { 
  set.seed(i)
  model2 <- train(SalePrice_ln~RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd, data = data1, method = "rf", trControl = ctrl) #view summary of k-fold CV 
  #model2 <- train(SalePrice_ln~RL+otherArea_ln+houseage+GrLivArea_ln+Mas+air_Y+Heat_Ex+BedroomAbvGr+Kit_Gd+F_place+GarageCars+Exter_Gd, data = data1, method = "lm", trControl = ctrl) #view summary of k-fold CV 
  #model3 <- train(SalePrice_ln~RL + otherArea_ln + houseage + GrLivArea_ln+ Mas + air_Y + Heat_Ex+HalfBath+BedroomAbvGr + Kit_Gd+F_place + GarageCars + Wood+ Exter_Gd , data =data1 , method = "lm", trControl = ctrl)
  
  form[i] = min(model2$resample[1])
  forr[i] = max(model2$resample[2])
  
  #treem[i] = min(model2$resample[1])
  #treer[i] = max(model2$resample[2])
  #qqm[i] = mean(unlist(model2$resample[1]))
  #qqr[i] = mean(unlist(model2$resample[2]))
  #qqqm[i] = mean(unlist(model3$resample[1]))
  #qqqr[i] = mean(unlist(model3$resample[2]))
  
  
} 


mean(qqm)
mean(qqr)
mean(qqqm)
mean(qqqr)


mean(treem)
mean(treer)

mean(form)
mean(forr)

data1
windows()
plot(c(1:100),b1)
write.csv(b1,"C:/Users/hchie/Downloads/model2.csv")
write.csv(b,"C:/Users/hchie/Downloads/model3.csv")
##----------------------------------------------------------------
##random forest
.libPaths("C:/R-4.2.3/library")
#install.packages("randomForest",lib = "C:/R-4.2.3/library")
library(randomForest)
library(MASS)
final_data$F_block
write.csv(final_data,"C:/Users/hchie/Downloads/final.csv")
set.seed(2334)
#final_data$Exter_Gd = ifelse(final_data$ExterQual == "Gd"|final_data$ExterQual == "Ex" ,1, 0)
#data1=final_data[,c("SalePrice_ln","RL","otherArea_ln","houseage","F_con","F_block","GrLivArea_ln","TotRmsAbvGrd","Yr_2006","Yr_2007","Yr_2008","Yr_2009","Slope_g","Type_1Fam","Shape_R","Mas","air_Y","Heat_Ex","FullBath","HalfBath","BedroomAbvGr","Kit_Gd","F_place","Garage_A","GarageCars","Wood","Open","ST_n","SC_n","Exter_Gd")]
#final_data
#data1
#data1 = na.omit(data1)
#SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,data1,nvmax=25,method = "forward")
#final_data$SalePrice
#final_data$SalePrice_ln1 = as.factor(final_data$SalePrice_ln)
rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd,data1,mtry=10,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
bag.house=randomForest(SalePrice_ln~., data=data1, mtry=(ncol(data1)-1))
data1
tuneRF(x=data1[,-1], y=data1[,1],ntreeTry= 500)

plot(bag.house$mse, type = "l", xlab = "Number of Trees", ylab = "OOB error", cex.lab = 1.2, col="blue") # OOB error for bagging
a =length(rf.house$mse)
lines(seq(from = 1,to = a, length =a), rf.house$mse, col = "red") # OOB error for random forest
legend("topright",legend = c("Bagging", "Random Forest"),col = c("blue", "red"), lty = c(1, 1))
pa=which.min(rf.house$mse)
pb=which.min(bag.house$mse)
points(pa,rf.house$mse[pa], col="red", cex=3, pch=20)
points(pb,bag.house$mse[pb], col="blue", cex=3, pch=20)

# Here we can see that the OOB error decrease drastically when the number of bootstrap trees start to grow.
# Moreover, the random forest slightly outperformed the bagging model

#rf.boston=randomForest(final_data$SalePrice_ln~final_data$RL + final_data$otherArea_ln + final_data$houseage + final_data$GrLivArea_ln+final_data$Mas + final_data$air_Y + final_data$Heat_Ex+final_data$HalfBath+final_data$BedroomAbvGr + final_data$Kit_Gd+final_data$F_place + final_data$GarageCars + final_data$Wood+final_data$ST_n,data1,mtry=8,importance=TRUE) # Here we choose m=4. Everything else is unchanged.

# ## Evaluate the result

##only have to change the "newdata" name
yhat.rf = predict(rf.house,newdata=data1)
mean((yhat.rf-data1$SalePrice_ln)^2) # We see that the estimated testing MSE drop further from 23.59273(for bagging) to 18.11686.
#length(yhat.rf)
#length(data1$SalePrice_ln)
# plot of variable importance.
importance(rf.house)
windows()
varImpPlot(rf.house)

#-----------------------
# 
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,data1,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# bag.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,data1, mtry=(ncol(data1)-1), ntree=500,importance=TRUE)
# bag.house
# plot(rf.house)
# which.min(rf.house$mse)
# #k fold
# #1
# 
# test1 = data1[1:199,]
# validation1 = data1[200:995,]
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation1,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# yhat.rf = predict(rf.house,newdata=test1)
# house.test=test1[,"SalePrice_ln"]
# mean((yhat.rf-house.test)^2)
# 
# 
# #2
# test2 = data1[200:398,]
# validation2 = data1[c(1:199,399:995),]
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation2,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# yhat.rf = predict(rf.house,newdata=test2)
# house.test=test2[,"SalePrice_ln"]
# mean((yhat.rf-house.test)^2)
# #3
# test3 = data1[399:597,]
# validation3 = data1[c(1:398,598:995),]
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation3,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# yhat.rf = predict(rf.house,newdata=test3)
# house.test=test3[,"SalePrice_ln"]
# mean((yhat.rf-house.test)^2)
# #4
# test4 = data1[598:796,]
# validation4 = data1[c(1:597,796:995),]
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation4,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# yhat.rf = predict(rf.house,newdata=test4)
# house.test=test4[,"SalePrice_ln"]
# mean((yhat.rf-house.test)^2)
# #5
# test5 = data1[797:995,]
# validation5 = data1[1:796,]
# rf.house=randomForest(SalePrice_ln~ RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n,validation5,mtry=9,importance=TRUE) # Here we choose m=4. Everything else is unchanged.
# yhat.rf = predict(rf.house,newdata=test5)
# house.test=test5[,"SalePrice_ln"]
# mean((yhat.rf-house.test)^2)


#test cleaning-------------------------------------------------------------
test_data = read.csv("C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\test.csv")

clear_1 = subset( final_data, MSZoning != "C"& MSZoning != "FV")
clear_2 = subset( clear_1 , HouseStyle == "1Story" | HouseStyle == "1.5Fin" | HouseStyle == "2Story")
clear_3 = subset( clear_2 , Foundation == "BrkTil" | Foundation == "CBlock" | Foundation == "PConc")
clear_4 = subset( clear_3 , GarageType != "NA")
final_data = subset( clear_4, Condition1 == "Norm")

# 控制變數
RL+otherArea_ln+houseage+F_con+F_block+GrLivArea_ln+TotRmsAbvGrd+Yr_2006+Yr_2007+Yr_2008+Yr_2009+Slope_g+Type_1Fam+Shape_R+Mas+air_Y+Heat_Ex+FullBath+HalfBath+BedroomAbvGr+Kit_Gd+F_place+Garage_A+GarageCars+Wood+Open+ST_n+SC_n+Exter_Gd


test_data$RL = ifelse(test_data$MSZoning == "RL" ,1, 0)
test_data$RL = ifelse(is.na(test_data$RL),0, test_data$RL)
test_data$LotArea[279]
test_data$GrLivArea[279]
test_data$LotArea[1359]
test_data$GrLivArea[1359]

area = test_data$LotArea-test_data$GrLivArea
test_data$otherArea_ln = ifelse((area > 0),log(area),0)
test_data$"1S" = ifelse(test_data$HouseStyle == "1Story" ,1, 0)
test_data$"1.5S" = ifelse(test_data$HouseStyle == "1.5Fin",1, 0)

test_data$houseage <- test_data$YrSold - test_data$YearBuilt

test_data$F_con = ifelse(test_data$Foundation == "PConc" ,1, 0)
test_data$F_block = ifelse(test_data$Foundation == "CBlock" ,1, 0)

test_data$GrLivArea_ln =log(test_data$GrLivArea)
#final_data =final_data[,-47]

#final_data$TotRmsAbvGrd

test_data$Yr_2006 = ifelse(test_data$YrSold == "2006" ,1, 0)
test_data$Yr_2007 = ifelse(test_data$YrSold == "2007" ,1, 0)
test_data$Yr_2008 = ifelse(test_data$YrSold == "2008" ,1, 0)
test_data$Yr_2009 = ifelse(test_data$YrSold == "2009" ,1, 0)

# 解釋變數

test_data$Slope_g = ifelse(test_data$LandSlope == "Gtl" ,1, 0)

test_data$Type_1Fam = ifelse(test_data$BldgType == "1Fam" ,1, 0)

test_data$Shape_R = ifelse(test_data$LotShape == "Reg" ,1, 0)

test_data$Mas = ifelse(test_data$MasVnrType != "None" ,1, 0)
test_data$Mas = ifelse(is.na(test_data$Mas) ,0, test_data$Mas)
test_data$air_Y = ifelse(test_data$CentralAir == "Y" ,1, 0)

test_data$Heat_Ex = ifelse(test_data$HeatingQC == "Ex" ,1, 0)

#final_data$FullBath
#final_data$HalfBath
#final_data$BedroomAbvGr

test_data$Kit_Gd = ifelse(test_data$KitchenQual == "Gd"|test_data$KitchenQual == "Ex" ,1, 0)
test_data$Kit_Gd = ifelse(is.na(test_data$Kit_Gd),0,test_data$Kit_Gd)
test_data$F_place = ifelse(test_data$Fireplaces != "0" ,1, 0)

test_data$Garage_A = ifelse(test_data$GarageType == "Attchd" ,1, 0)
test_data$Garage_A = ifelse(is.na(test_data$Garage_A) ,0, test_data$Garage_A)
test_data$GarageCars = ifelse(is.na(test_data$GarageCars),1.5,test_data$GarageCars)


mm = test_data$GarageCars[test_data$GarageType== "Detchd"]
mm = na.omit(mm)
mean(mm)
test_data$Wood = ifelse(test_data$WoodDeckSF != "0" ,1, 0)

test_data$Open = ifelse(test_data$OpenPorchSF != "0" ,1, 0)

test_data$SC_n = ifelse(test_data$SaleCondition == "Normal" ,1, 0)

test_data$ST_n = ifelse(test_data$SaleType == "WD" ,1, 0)
test_data$ST_n = ifelse(is.na(test_data$ST_n),0,test_data$ST_n)



#data cleaning
test_data$Exter_Gd = ifelse(test_data$ExterQual == "Gd"|test_data$ExterQual == "Ex" ,1, 0)
test_data1=test_data[,c("RL","otherArea_ln","houseage","F_con","F_block","GrLivArea_ln","TotRmsAbvGrd","Yr_2006","Yr_2007","Yr_2008","Yr_2009","Slope_g","Type_1Fam","Shape_R","Mas","air_Y","Heat_Ex","FullBath","HalfBath","BedroomAbvGr","Kit_Gd","F_place","Garage_A","GarageCars","Wood","Open","ST_n","SC_n","Exter_Gd")]

write.csv(test_data1,"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\test_data1.csv")

##test
OLS_result = predict(model_OLS,newdata = test_data1)
Best_result = predict(model_Best,newdata = test_data1)
tree_result = predict(tree.house,newdata = test_data1)
rf_result = predict(rf.house,newdata = test_data1)
bag_result = predict(bag.house,newdata = test_data1)
length(rf_result)

write.csv(exp(OLS_result),"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\a.csv")
write.csv(exp(Best_result),"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\a.csv")
write.csv(exp(tree_result),"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\a.csv")
write.csv(exp(bag_result),"C:\\Users\\hchie\\Downloads\\house-prices-advanced-regression-techniques\\a.csv")
