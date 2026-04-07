# 24-02-2026

## Linear Discriminant Analysis ####

library(ElemStatLearn)
data(SAheart)
head(SAheart)
summary(SAheart)
heart<-SAheart[,-5] # remove categorical variable 

n<-nrow(heart)
set.seed(1234)
index<-sample(1:n,ceiling(n/2),replace=F)

library(MASS)
out.lda<-lda(chd~.,data=heart[index,])
yhat.lda<-predict(out.lda,newdata=heart[-index,])$class

table(Yhat=yhat.lda,trueY=heart$chd[-index])
mean(yhat.lda!=heart$chd[-index])

## Comparison with Logistic Regression ####
out.lr<-glm(chd~.,data=heart[index,], family="binomial")
phat.lr<-predict(out.lr,newdata=heart[-index,],type="response")
yhat.lr<-ifelse(phat.lr>0.5,1,0)

table(That=yhat.lr,TrueY=heart$chd[-index])
mean(yhat.lr!=heart$chd[-index])

## Comparison with QDA ####

out.qda<-qda(chd~.,data=heart[index,])
yhat.qda<-predict(out.qda,newdata=heart[-index,])$class

table(Yhat=yhat.qda,trueY=heart$chd[-index])
mean(yhat.qda!=heart$chd[-index])


# Model Selection ####
library(ElemStatLearn)
library(leaps)
data("prostate")
head(prostate)

x<-prostate[,-ncol(prostate)]
?regsubsets

