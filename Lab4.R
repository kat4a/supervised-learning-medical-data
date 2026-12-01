# 3-03-2026
# Regularization and dimension reduction ####

## Ridge regression model ####
# install.packages("glmnet")  # see packs.R
library(glmnet)
?glmnet

x<-model.matrix(lpsa~.,prostate[,-ncol(prostate)])[,-1]
y<-prostate$lpsa

grid<-10^seq(10,-2,length.out=100)

ridge.mod<-glmnet(x,y,alpha=0,lambda=grid)

dim(coef(ridge.mod))
ridge.mod$lambda[50]
coef(ridge.mod)[,50]
sqrt(sum(coef(ridge.mod)[-1,50]^2))

ridge.mod$lambda[60]
coef(ridge.mod)[,60]
sqrt(sum(coef(ridge.mod)[-1,60]^2))

predict(ridge.mod,type="coefficients",s=50)

### Training class validation set ####
n<-nrow(x)
set.seed(1234)
train<-sample(1:n,ceiling(n/2),replace=F)
head(train)

ridge.mod<-glmnet(x[train,],y[train],alpha=0,lambda=grid)
ridge.pred<-predict(ridge.mod,newx=x[-train,],s=4)
mean((ridge.pred-y[-train])^2)

set.seed(1234)
cv.ridge<-cv.glmnet(x[train,],y[train],alpha=0)
plot(cv.ridge)
cv.ridge$lambda.min
cv.ridge$lambda.1se

best.lambda<-cv.ridge$lambda.min
ridge.pred<-predict(cv.ridge,newx=x[-train,],s=best.lambda)
mean((y[-train]-ridge.pred)^2)

ridge.pred2<-predict(ridge.mod,newx=x[-train,],s=best.lambda)

ridge.betas<-predict(ridge.mod,x=x[train,],y=y[train],s=best.lambda,type="coefficients")


## Lasso ####
lasso.mod<-glmnet(x[train,],y[train],alpha=1)
plot(lasso.mod)

set.seed(1234)
cv.out<-cv.glmnet(x[train,],y[train],alpha=1)
plot(cv.out)

best.lambda<-cv.out$lambda.min

lasso.betas<-predict(lasso.mod,s=best.lambda,type="coefficients")

lasso.pred<-predict(lasso.mod,newx=x[-train,],s=best.lambda)

mean((y[-train]-lasso.pred)^2)


## Dimension reduction via Principal Components Regression (PCR) ####

# install.packages("pls")  # see packs.R
library(pls)
?pcr

set.seed(1234)
pcr.fit<-pcr(lpsa~.,data=prostate[,-ncol(prostate)],
             scale=T,validation="CV")
summary(pcr.fit)

validationplot(pcr.fit,val.type="MSEP",legendpos="top")

ncomp.onesigma<-selectNcomp(pcr.fit,method="onesigma",plot=T)

### Validation set ####
set.seed(1234)
train<-sample(1:n,ceiling(n/2),replace=F)

set.seed(1234)
pcr.fit<-pcr(lpsa~.,data=prostate[,-ncol(prostate)],subset=train,
             scale=T,validation="CV")

validationplot(pcr.fit,val.type="MSEP",legendpos="top")
pred.pcr<-predict(pcr.fit,prostate[-train,1:8],ncomp=5)
mean((prostate$lpsa[-train]-pred.pcr)^2)

### Alternatively, using eigen ####
x.pcs<-eigen(cor(prostate[train,1:8]))$vectors
# equivalent to derive the pc's from the standardized data

mean.x<-apply(prostate[train,1:8],2,mean)
sd.x<-apply(prostate[train,1:8],2,sd)

test.x<-scale(prostate[-train,1:8],center=mean.x,scale=sd.x)
train.x<-scale(prostate[train,1:8],T,T)

train.pcs<-train.x%*%x.pcs[,1:5]
test.pcs<-test.x%*%x.pcs[,1:5]

data.pcs<-data.frame(y=c(prostate$lpsa[train],prostate$lpsa[-train]),
                     rbind(train.pcs,test.pcs))

out.pcs<-lm(y~.,data.pcs,subset=1:length(train))
yhat.pcs<-predict(out.pcs,newdata=data.pcs[(length(train)+1):nrow(data.pcs),])
mean((prostate$lpsa[-train]-yhat.pcs)^2)
