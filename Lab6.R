## Support Vector Machines ####

# Fit a Support Vector Classifier (i.e. SVM with linear kernel) to classify 
# the observations on the training set. Choose in CV the optimal cost parameter 
# between 0.001,0.01,0.1,1,5,10,100. Estimate the test error.

# install.packages("e1071")  # see packs.R
library(e1071)


p<-ncol(SAheart)-1
x<-SAheart[,-10]
y<-SAheart[,10]
heart<-data.frame(chd=as.factor(y),x)
n<-nrow(heart)

svmfit<-svm(chd~.,data=heart,kernel='linear',cost=100)
summary(svmfit)
?tune

## Support Vector Classifier ####

cost.opt<-c(0.001,0.01,0.1,1,5,10,100)


set.seed(1234)
train<-sample(1:n, ceiling(n/2))
heart.test<-heart[-train,]
tune.out<-tune(svm,chd~.,data=heart[train,],kernel='linear',
               ranges=list(cost=cost.opt))

summary(tune.out)
tune.out$best.model

y.hat<-predict(tune.out$best.model,data=heart[-train,])
table(y.hat,heart$chd[-train])
mean(y.hat!=heart$chd[-train])


## SVM, Radial kernel ####

# Fit an SVM using a (non-linear) radial kernel; tune the gamma (1,2,3,4,5) and 
# the cost (0.1,1,10,100,1000) parameters in cross-validation. 
# Estimate the test error.

gamma.opt<-c(1,2,3,4,5)
cost.opt<-c(0.1,1,10,100,1000)

set.seed(1234)

tune.out<-tune(svm,chd~.,data=heart[train,],kernel='radial',
             ranges=list(cost=cost.opt, gamma=gamma.opt))

y.hat<-predict(tune.out$best.model,data=heart[-train,])
table(y.hat,heart$chd[-train])
mean(y.hat!=heart$chd[-train])

## SVM, Poliynomial kernel ####

# Fit an SVM using a (non-linear) polynomial kernel; tune the degree (1,2,3,4,5) 
# and the cost (0.1,1,10,100,1000) parameters in cross-validation. 
# Estimate the test error.

degree.opt<-c(1,2,3,4,5)
cost.opt<-c(0.1,1,10,100,1000)

set.seed(1234)

tune.out<-tune(svm,chd~.,data=heart[train,],kernel='polynomial',
               ranges=list(cost=cost.opt, d=degree.opt))

y.hat<-predict(tune.out$best.model,data=heart[-train,])
table(y.hat,heart$chd[-train])
mean(y.hat!=heart$chd[-train])
head(train)
head(heart[train,])
summary(tune.out)
head(y.hat)
