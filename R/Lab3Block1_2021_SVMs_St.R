# Lab 3 block 1 of 732A99/TDDE01/732A68 Machine Learning
# Author: jose.m.pena@liu.se
# Made for teaching purposes

library(kernlab)
set.seed(1234567890)

data(spam)
foo <- sample(nrow(spam))
spam <- spam[foo,]
tr <- spam[1:3000, ]
va <- spam[3001:3800, ]
trva <- spam[1:3800, ]
te <- spam[3801:4601, ] 

by <- 0.3
err_va <- NULL
for(i in seq(by,5,by)){
  filter <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=i,scaled=FALSE)
  mailtype <- predict(filter,va[,-58])
  t <- table(mailtype,va[,58])
  err_va <-c(err_va,(t[1,2]+t[2,1])/sum(t))
}

filter0 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter0,va[,-58])
t <- table(mailtype,va[,58])
err0 <- (t[1,2]+t[2,1])/sum(t)
err0

filter1 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter1,te[,-58])
t <- table(mailtype,te[,58])
err1 <- (t[1,2]+t[2,1])/sum(t)
err1

filter2 <- ksvm(type~.,data=trva,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter2,te[,-58])
t <- table(mailtype,te[,58])
err2 <- (t[1,2]+t[2,1])/sum(t)
err2

filter3 <- ksvm(type~.,data=spam,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter3,te[,-58])
t <- table(mailtype,te[,58])
err3 <- (t[1,2]+t[2,1])/sum(t)
err3

# Questions

# 1. Which filter do we return to the user ? filter0, filter1, filter2 or filter3? Why?

# # We return to the user the filter3, which is the whole dataset trained on the test data. More training data generally gives a better model, and C has already been selected. filter0 and filter1 are trained on only 3000 points. filter2 uses 3800. filter3 uses everything, so it's the best classifier we can build.

# 2. What is the estimate of the generalization error of the filter returned to the user? err0, err1, err2 or err3? Why?

# * err0 is measured on va, which was used to pick C. It is optimistically biased.
# * err1 is unbiased, but it estimates the error of a model trained on only 3000 points, which is slightly worse than what we return.
# * err2 is unbiased because te was never used for training or for choosing C. The filter was trained on 3800 points, which is the closest we can get to filter3 while keeping a clean test set. It is the best estimate of the returned filter's error.
# * err3 is measured on te, but filter3 was trained on te (it's part of spam), so it is far too optimistic.

# 3. Implementation of SVM predictions.

sv<-alphaindex(filter3)[[1]]
co<-coef(filter3)[[1]]
inte<- - b(filter3)
k<-NULL
for(i in 1:10){ # We produce predictions for just the first 10 points in the dataset.
  k2<-NULL
  for(j in 1:length(sv)){
    k2<- # Your code here
  }
  k<-c(k, # Your code here)
}
k
predict(filter3,spam[1:10,-58], type = "decision")

# my implementation

rbf <- rbfdot(sigma = 0.05)   # same kernel as in ksvm
sv <- alphaindex(filter3)[[1]]
co <- coef(filter3)[[1]]
inte <- - b(filter3)
k <- NULL
for(i in 1:10){ # We produce predictions for just the first 10 points in the dataset.
  k2 <- NULL
  for(j in 1:length(sv)){
    k2 <- c(k2, rbf(as.numeric(spam[sv[j], -58]), as.numeric(spam[i, -58])))
  }
  k <- c(k, sum(co * k2) + inte)
}
k
predict(filter3, spam[1:10, -58], type = "decision")



