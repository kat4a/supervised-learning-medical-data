## 17-02-2026
library(ElemStatLearn)
data(SAheart)
head(SAheart)
summary(SAheart)
heart <- SAheart

pairs(heart[,-10], 
      col=ifelse(heart$chd==1, "coral", "blue"))


## Logistic Regression ####

#indexed#

### Full Model ####
out.glm<-glm(chd~.,data=heart,family="binomial")
summary(out.glm)

### Reduced Model ####
out.lr<-glm(chd~tobacco+ldl+famhist+typea+age, 
            data=heart,family="binomial")
summary(out.lr)

### Cross-Validation Error ####
k<-5
n<-nrow(heart)

set.seed(1234)
folds<-sample(1:k,n,replace=T)
table(folds)

err.cv<-NULL
p.hat.vec<-y.hat.vec<-rep(NA,n)
x<-subset(heart,select=c("chd","tobacco", "ldl",
          "famhist","typea","age"))

for (i in 1:k){
  x.test<-x[folds==i,]
  x.train<-x[folds!=i,]
  y.test<-x$chd[folds==i]
  
  out.log.cv<-glm(chd~.,data=x.train,
                  family="binomial")
  p.hat<-predict(out.log.cv,newdata=x.test,
                 type="response")
  y.hat<-ifelse(p.hat>0.5,1,0)
  
  err.cv[i]<-mean(y.hat!=y.test)
  y.hat.vec[folds==i]<-y.hat
  p.hat.vec[folds==i]<-p.hat
  
} 

mean(err.cv) # Cross-Validation Error
table(True=heart$chd,Pred=y.hat.vec) # Confusion Matrix

#install.packages("pROC")
library("pROC")
myroc<-roc(heart$chd,p.hat.vec,xaxs="i",yaxs="i")
plot(myroc)
myroc$auc

## Naive Bayes ####
#install.packages("klaR")
library(klaR)

n<-nrow(heart)
x<-heart[,-10]
y<-heart[,10]

set.seed(1234)
folds<-sample(1:k,n,replace=T)
table(folds)

err.cv.k<-NULL
err.cv.g<-NULL

for (i in 1:k){
  x.test<-x[folds==i,]
  x.train<-x[folds!=i,]
  y.test<-y[folds==i]
  y.train<-y[folds!=i]
  
  out.nb.k<-NaiveBayes(x=x.train,
                       grouping = as.factor(y.train),
                       usekernel = T)
  y.hat.k<-predict(out.nb.k,newdata = x.test)$class
  err.cv.k[i]<-mean(y.hat.k!=y.test)
  
  out.nb.g<-NaiveBayes(x=x.train,
                       grouping = as.factor(y.train),
                       usekernel = F)
  y.hat.g<-predict(out.nb.g,newdata = x.test)$class
  err.cv.g[i]<-mean(y.hat.g!=y.test)
  
} 

mean(err.cv.k)
mean(err.cv.g)


##  23-02-2026

## k-Nearest Neighbors ####
heart
n<-nrow(heart)
x<-heart[,-c(5,10)] #removing categorical variable and the response 
y<-heart[,10] #extracting the response

set.seed(1234)
index<-sample(1:n,ceiling(n/2),replace=F)

train.x<-x[index,]
train.y<-y[index]
test.x<-x[-index,]
test.y<-y[-index]

train.std<-scale(train.x, T,T) #standardized training set
mu.train<-apply(train.x,2,mean)
sd.train<-apply(train.x,2,sd)

# To standardized training set  according to the 
test.sdt<-scale(test.x,mu.train,sd.train)

n.tr<-nrow(train.x) #no. units in training set
 
set.seed(1234)
folds<-sample(1:5,n.tr,replace=T)
table(folds)

k<-c(1,3,5,11,15,25,45,105)
err.cv<-matrix(NA,5,length(k),dimnames=list(NULL,paste0("K=",k)))

library(class)

for (i in 1:5){
  te.x<-train.std[folds==i,]
  tr.x<-train.std[folds!=i,]
  tr.y<-train.y[folds!=i]
  te.y<-train.y[folds==i]
  
  for (j in 1:length(k)){
    y.hat<-knn(tr.x,te.x,cl=tr.y,k=k[j])
    err.cv[i,j]<-mean(y.hat!=te.y)
  }
}

# CV error for each n. of neighbors
apply(err.cv,2,mean)

# Best no. of neighbors 
best.k<-k[which.min(apply(err.cv,2,mean))]

yhat.test<-knn(train.sdt,test.sdt,k=best.k,cl=train.y)

table(Yhat=yhat.test,TrueY=test.y)

mean(yhat.test!=test.y)
