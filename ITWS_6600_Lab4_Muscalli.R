library(ggplot2)
library(ggfortify)
library(GGally)
library(e1071)
library(class)
library(psych)
library(readr)
library(caret)
library(ggfortify)

## set working directory so that files can be referenced without the full path
setwd("/Users/mickeymuscalli/Documents/Data Analytics/Lab4")

## read dataset
wine <- read_csv("wine.data", col_names = FALSE)

## set column names
names(wine) <- c("Type","Alcohol","Malic acid","Ash","Alcalinity of ash","Magnesium","Total phenols","Flavanoids","Nonflavanoid Phenols","Proanthocyanins","Color Intensity","Hue","Od280/od315 of diluted wines","Proline")

## inspect data frame
head(wine)

## change the data type of the "Type" column from character to factor
####
# Factors look like regular strings (characters) but with factors R knows 
# that the column is a categorical variable with finite possible values
# e.g. "Type" in the Wine dataset can only be 1, 2, or 3
####

wine$Type <- as.factor(wine$Type)



#pairs.panels## visualize variables
pairs.panels(wine[,-1],gap = 0,bg = c("red", "yellow", "blue")[wine$Type],pch=21)

ggpairs(wine, ggplot2::aes(colour = Type))

###

#Split into two dataframes
X <- wine[,2:14]
Y <- wine[,1]
Y
wine.train[,1]
#Create and scale matrix for non-type values
Xmat <- as.matrix(X)
Xc <- scale(Xmat, center = T, scale = F)

#Perform PCA
principal_components <- princomp(Xc)
summary(principal_components)

principal_components$loadings
principal_components$scores

#Plot all PCs
plot(principal_components)

##Scatter plot of dataset in PCs
ggplot(principal_components$scores, aes(x = Comp.1, y = Comp.2)) + geom_point(color="blue")


## kNN Model

#Input variables
input.variables <- c(2:14)
input.variables

input.variables2 <- c(1:2)
input.variables2

#Sample subset (2/3rd training, 1/3rd testing from 178 rows)
s.train <- sample(178,119)
s.train

#Create training and testing sets (All variables and PC1, PC2 variables) 
wine.train <- wine[s.train,]
wine.test <- wine[-s.train,] 
wine.cl <- wine.train$Type
wine.cl.test <- wine.test$Type


PC.scores <- principal_components$scores

wine.train2 <- PC.scores[s.train,]
wine.test2 <- PC.scores[-s.train,] 


#Check subset dimensions
dim(wine.train)
dim(wine.test)
length(wine_cl)

#Knn models
knn.predicted <- knn(wine.train[,input.variables], wine.test[,input.variables], wine.cl, k=5)

knn.predicted2 <- knn(wine.train2[,input.variables2], wine.test2[,input.variables2], wine.cl, k=5)


#Evaluate models
knn.table <- table(knn.predicted, wine.cl.test, dnn=list('predicted','actual'))
knn.accuracy = (sum(diag(knn.table)) / 59)
knn.accuracy

knn.table2 <- table(knn.predicted2, wine.cl.test, dnn=list('predicted','actual'))
knn.accuracy2 = (sum(diag(knn.table2)) / 59)
knn.accuracy2
