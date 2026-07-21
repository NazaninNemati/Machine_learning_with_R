library (psych)
library (rgl)
data<- read.csv ("diabet_file.csv")
head (data)
X=as.matrix (data)
dim (X)
class (data)
summary (X)
str (X)

cov=cov (X)  
cor=cor (X)
cor
image (cor) 

#آزمون کروی بارتلت
cortest.bartlett (cor,n=100)


eigen=eigen (cor (X))
eigen

Xd<- as.data.frame (X)
sapply (Xd, var)

#Principal components analysis
pca=princomp (X,cor = TRUE)
summary (pca, loadings = TRUE)

#Estimating the number of PCs

Screeplot<-eigen$values/sum (eigen$values)
plot (Screeplot, type = "o")
title ("Scree plot")


# Biplot 
#biplot (pca,col=c ("gray","black"),xlab="PC1",ylab="PC2")
library (factoextra)
color = rainbow (12,alpha =1)
fviz_pca_biplot (pca, 
                 repel = TRUE,            
                 col.var =color ,   
                 col.ind = "gray",
                 legend= "none",
                 xlab = "pc1",
                 ylab= "pc2")       

#پراکندگی
pc <- pca$scores

plot (pc[,1], pc[,2],
      xlab = "PC1", ylab = "PC2")
plot (pc[,1], pc[,2],type="n",xlab = "PC1", ylab = "PC2")
text (pc[,1], pc[,2],labels = 1:nrow (pc),col=rainbow (12))

plot (pca$scores[,1],pca$scores[,2],xlab="PC1",ylab="PC2")
open3d ()
plot3d (pca$scores[,1],pca$scores[,2],pca$scores[,3],xlab="PC1",ylab="PC2",zlab = "PC3")


#EFA
#test k
pvl<- c ()
for (j in 1:7){
  fact=factanal (X, factors =j,method = "mle",n.obs=100)
  pvl[j]<- fact$PVAL}
pvl
length (pvl)

fact1=factanal (X, factors = 4,method = "mle")
fact1
fact3<-factanal (covmat = cov, factors =7,method = "mle",rotation="varimax")
#factp<-factanal (covmat = cov, factors =4,method = "mle",rotation="promax")

p=12
k=8
df= ( (p-k)^2- (p+k))/2
df
#################
fact<-factanal (X,5,scores = "regression")
names (fact)

plot (fact$scores[,1],fact$scores[,2],col=2)

x1<-X[1:50,]
x2<-X[- (1:50),]
fact1<-factanal (x1,7,scores = "regression")
fact2<-factanal (x2,7,scores = "regression")
plot (fact$scores[,1],fact$scores[,2],col=5,pch=16)
points (fact1$scores[,1],fact1$scores[,2],col=6,pch=16)
points (fact2$scores[,1],fact2$scores[,2],col=7,pch=16)
legend ("bottomleft",c ("together","pastor","grant-white"),fill=c ("5","6","7"))


#clustering

X<- as.data.frame (X)
head (X)

dim (X)
sapply (X, var)

# سلسله مراتبي
SD <- sapply (X, function (x) sd (x))
xstandard <- sweep (X, 2, SD, FUN = "/")#داده‌ها استاندارد مي شوند

dist_matrix <- dist (xstandard, method = "euclidean")  

hc <- hclust (dist_matrix, method = "ward.D") 
#hc <- hclust (dist_matrix, method = "single") 

plot (hc, main = "Agglomerative Hierarchical Clustering (ward Linkage)")
rect.hclust (hc,k=3, border = "purple")

# تعداد خوشه‌ها به تعداد دلخواه
lab=cutree (hc, k = 3)
names (lab)<- row.names (data)
lab
#تعداد خوشه‌ها با ارتفاع دلخواه
lab2=cutree (hc, h = 30)

pc <- princomp (dist_matrix, cor = TRUE)
lim <- range (pc$scores[,1])

plot (pc$scores[,1:2], type = "n",
      xlim = lim, ylim = lim)

text (pc$scores[,1:2], labels = lab2, cex = 0.6)


#kmeans

X<- as.data.frame (X)
head (X)

dim (X)
sapply (X, var)

# SD

SD <- sapply (X, function (x) sd (x))
xstandard <- sweep (X, 2, SD, FUN = "/")#داده‌ها استاندارد مي شوند
sapply (xstandard, var)

head (xstandard)

n <- nrow (xstandard)

wss <- rep (0, 11) #مقدار اولیه 
wss[1] <- (n - 1) * sum (sapply (xstandard, var)) # برای کل جامعه
p=12
for (i in 2: (p-1))
  wss[i] <- sum (kmeans (xstandard,centers = i)$withinss)
wss

plot (1: (p-1), wss, type = "b", xlab = "تعداد خوشه‌ها",
      ylab = "مجموع مربعات داخل گروه (WSS)")

km=kmeans (xstandard, centers = 3)
km

kmeans (xstandard, centers = 3)$centers *SD

xpca <- prcomp (xstandard)

plot (xpca$x[, 1:2],  pch = km$cluster, col = km$cluster,cex=1.25)
abline (v = c (-2.70,1), lty = 2, lwd = 2, col=4)
















