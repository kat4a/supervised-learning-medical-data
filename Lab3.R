# Lab III - 26.02.2026

# Model Selection ####
library(ElemStatLearn)

# install.packages('leaps')
library(leaps)

data("prostate")
head(prostate)

x<-prostate[,-ncol(prostate)]
?regsubsets

## Best subset selection####
regfit.full<-regsubsets(lpsa~.,x)
out.summary<-summary(regfit.full)
names(out.summary)


par(mfrow=c(2,2)) #divide the plot windows
#in a grid of 2 rows and 2 columns
plot(out.summary$rss, xlab="No. of variables", ylab="RSS", type="l")
plot(out.summary$adjr2, xlab="No. of variables", ylab="adjr2", type="l")
plot(out.summary$bic, xlab="No. of variables", ylab="bic", type="l")
plot(out.summary$cp, xlab="No. of variables", ylab="cp", type="l")


#Forward search###
regfit.fwd<-regsubsets(lpsa~.,x, method="forward")
summary(regfit.fwd)

## Prediction function for regsubsets()###
predict.regsubsets<-function(object,newdata,id,...){
  form<-as.formula(object$call[[2]])
  mat<-model.matrix(form,newdata)
  coefi<-coef(object, id=id)
  y.hat<-mat[,names(coefi)]%*%coefi
  return(y.hat)
}
#validation set approach###
n<-nrow(prostate)
set.seed(1234)
index<-sample(1:n, ceiling(n/2))
head(index)

regfit.best<-regsubsets(lpsa~.,x[index,])

test.matrix<-model.matrix(lpsa~.,x[-index,])
val.error<-rep(NA,8)
for (i in 1:8){
  yhat<-predict(regfit.best,newdata=x[-index,], id=i)
  val.error[i]<-mean((yhat-x$lpsa[-index])^2)
}

#Cross-validation###
set.seed(1234)
folds<-sample(1:5,n,replace=T)
head(folds)

cv.error<-matrix(NA, 5,8)
for (i in 1:5){
  out.reg<-regsubsets(lpsa~.,x[folds!=i,])
  for (j in 1:8){
    yhat<-predict(out.reg,x[folds==i,], id=j)
    cv.error[i,j]<-mean((yhat-x$lpsa[folds==i])^2)
  }
}

dev.off()
plot(apply(cv.error, 2, mean), type="l")


#Model selection for logistic regression###

n<-nrow(SAheart)
set.seed(1234)
index<-sample(1:n, ceiling(n/2))
head(index)
library(MASS)
out.glm<-glm(chd~.,data=SAheart[index,], family="binomial")
?stepAIC


both<-stepAIC(out.glm,direction="both")
