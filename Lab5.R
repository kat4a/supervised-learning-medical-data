# 5-03-2026

# Decision Trees ####
## Regression Trees ####

library(ElemStatLearn)
data(prostate)

# Build a regression tree on a subset of the original dataset. 
# Plot the obtained tree and estimate the test error via validation set approach.

x<-prostate[,-nrow(prostate)]
p<-ncol(x)-1
n<-nrow(x)

set.seed(1234)
train<-sample(1:n,ceiling(n/2))
length(train)
x.test<-x[-train,]

library(tree)
tree.prostate<-tree(lpsa~.,x,subset=train)
summary(tree.prostate)
plot(tree.prostate)
text(tree.prostate,pretty=0,digits=3,cex=0.7)

tree.pred<-predict(tree.prostate,x.test)
mean((prostate$lpsa-tree.pred)^2) #MSE=1.48

set.seed(1234)
cv.tree.prostate<-cv.tree(tree.prostate, K=5, FUN=prune.tree)
names(cv.tree.prostate)
which.min(cv.tree.prostate$dev)
best.terminal<-cv.tree.prostate$size[which.min(cv.tree.prostate$dev)]

prune.tree<-prune.tree(tree.prostate,best=best.terminal)
plot(prune.tree)
text(prune.tree,pretty=0)

cv.tree.pred<-predict(prune.tree,x.test)
mean((prostate$lpsa-cv.tree.pred)^2) #MSE=1.44

## Classification Trees ####

data(SAheart)

# Fit a classification tree in order to predict chd using all variables 
#and estimate the test error via validation set approach.
# Prune the tree and estimate again the test error.

n<-nrow(SAheart)
SAheart$chd=as.factor(SAheart$chd)
x<-SAheart[,-10]
y<-SAheart[,10]
heart<-data.frame(chd=as.factor(y),x)

set.seed(1234)
train<-sample(1:n,ceiling(n/2))
heart.test<-heart[-train,]

tree.heart<-tree(chd~.,heart,subset=train)
summary(tree.heart)
plot(tree.heart)
text(tree.heart,cex=0.4,pretty=0)

tree.pred.heart<-predict(tree.heart,heart.test,type="class")

#kjhfkujbls

set.seed(1234)
cv.heart<-cv.tree(tree.heart,FUN=prune.misclass)
cv.heart$size[which.min(cv.heart$dev)]


prune.heart<-prune.misclass(tree.heart,best=cv.heart$size[which.min(cv.heart$dev)])
summary(prune.heart)
plot(prune.heart)
text(prune.heart,pretty=0)

prune.pred.heart<-predict(prune.heart,heart.test,type="class")

prune.heart2<-prune.misclass(tree.heart,best=15)
summary(prune.heart2)
plot(prune.heart2)
text(prune.heart2,pretty=0,cex=0.7)





#hktfkytdy


# Bagging, Random Forests ####
## Regression Trees ####

library(ElemStatLearn)
data(prostate)

# Perfom bagging on the dataset and estimate the test error. 
# Which are the most important predictors?
# Run random forests on the dataset and estimate the test error. 
# Which are the most important predictors?

x<-prostate[,-nrow(prostate)]
p<-ncol(x)-1
n<-nrow(x)

set.seed(1234)

train<-sample(1:n,ceiling(n/2))
length(train)

x.test<-x[-train,]

library(randomForest)
?randomForest

bag.prostate<-randomForest(lpsa~.,data=x,subset=train,
                           mtry=ncol(x)-1,importance=T)
importance(bag.prostate)
varImpPlot(bag.prostate)

yhat.bag<-predict(bag.prostate,newdata=x[-train,])
mean((x.test$lpsa-yhat.bag)^2) # 0.2984166

set.seed(1234)
rf.prostate<-randomForest(lpsa~.,data=x,subset=train,importance=T)

importance(rf.prostate)
varImpPlot(rf.prostate)

yhat.rf<-predict(rf.prostate,newdata=x[-train,])
mean((x.test$lpsa-yhat.rf)^2) # 0.3548451

## Classification Trees ####

#hktfkytdy

# 10/03/2026
# Boosting ####

## Classification Trees ####

# Fit boosted classification trees to the SAheart data set. 
# Choose the best number of trees among 25, 50, 100, 150.
# Estimate the test error and compare it with that of bagging and random forests.

install.packages('gbm')
library(gbm)
?gbm

p<-ncol(SAheart)-1
x<-SAheart[,-10]
y<-SAheart[,10]
n<-nrow(heart)

set.seed(1234)
train<-sample(1:n, ceiling(n/2))
heart_test<-heart[-train,]

boost.out<-gbm(chd~.,data=SAheart[train,],distribution = 'bernoulli',
               n.trees=100,interaction.depth = 1,bag.fraction = 1)

## Tuning the # of trees
set.seed(1234)
heart.train<-SAheart[train,]
n.tr<-nrow(heart.train)
folds<-sample(1:5,n.tr,replace=T)
table(folds)
b<-c(25, 50, 100, 150)

err.cv<-matrix(NA,5,length(b),dimnames = list(NULL,paste0("M=",b)))

for (i in 1:5) {
  x.train<-heart.train[folds!=i,]
  x.test<-heart.train[folds==i,]
  
  for (j in 1:length(b)){
    boost.out<-gbm(chd~.,data=x.train,distribution='bernoulli',
                   n.trees=b[j],interaction.depth=1,bag.fraction=1)
    phat<-predict(boost.out,newdata = x.test,n.trees=b[j],type='response')
    yhat<-ifelse(phat>0.5,1,0)
    err.cv[i,j]<-mean(x.test$chd!=yhat)
  }
}


colMeans(err.cv)

bestM<-b[which.min(colMeans(err.cv))]


boost.out<-gbm(chd~.,data=SAheart[train,],distribution = 'bernoulli',
               n.trees=bestM,interaction.depth = 1,bag.fraction = 1)

p.hat<-predict(boost.out,newdata=SAheart[-train,],n.trees=bestM,type='response')
y.hat<-ifelse(p.hat>0.5,1,0)
mean(y.hat!=SAheart$chd[-train])
