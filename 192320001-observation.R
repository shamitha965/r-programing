# 1. Create numeric, character, logical vectors
num_vec <- c(10, 20, 30, 40, 50)
char_vec <- c("Arun", "Bina", "Chetan")
log_vec <- c(TRUE, FALSE, TRUE, TRUE)

print(num_vec); print(class(num_vec))
print(char_vec); print(class(char_vec))
print(log_vec); print(class(log_vec))


# 2. Labeled matrices (row-wise & column-wise)
m1 <- matrix(1:20, nrow=5, ncol=4, byrow=TRUE)
rownames(m1) <- paste("R",1:5,sep="")
colnames(m1) <- paste("C",1:4,sep="")
print(m1)

m2 <- matrix(1:9, nrow=3, ncol=3, byrow=FALSE)
rownames(m2) <- paste("R",1:3,sep="")
colnames(m2) <- paste("C",1:3,sep="")
print(m2)

m3 <- matrix(1:4, nrow=2, ncol=2, byrow=TRUE)
rownames(m3) <- c("A","B")
colnames(m3) <- c("X","Y")
print(m3)


# 3. 3D Array
arr1 <- array(1:24, dim=c(3,4,2))
print(arr1)


# 4. Array with dimension names
arr2 <- array(1:8, dim=c(2,2,2),
              dimnames=list(Row=c("R1","R2"),
                            Col=c("C1","C2"),
                            Layer=c("L1","L2")))
print(arr2)
print(arr2["R2","C1","L2"])


# 5. Factors
height <- factor(c("Low","Medium","High","Medium","Low"))
print(height)

set.seed(101)
letters_sample <- factor(sample(LETTERS[1:5], 10, replace=TRUE))
print(letters_sample)


# 6. List with vector, matrix, function
vec <- c(5,10,15)
mat <- matrix(1:6, nrow=2)
square_fun <- function(x) x^2
my_list <- list(Vector=vec, Matrix=mat, Function=square_fun)
print(my_list)


# 7. Basic Programs
# Factors of number
n <- 18
f <- c()
for(i in 1:n){
  if(n %% i == 0) f <- c(f,i)
}
print(f)

# Random integers
set.seed(50)
print(sample(-50:50,10))

# FizzBuzz
for(i in 1:50){
  if(i%%15==0) print("FizzBuzz")
  else if(i%%3==0) print("Fizz")
  else if(i%%5==0) print("Buzz")
  else print(i)
}


# 8. Normal distribution count
set.seed(200)
x <- rnorm(200)
freq <- table(round(x))
print(as.data.frame(freq))


# 9. Empty plot
plot(0, type="n", xlim=c(0,20), ylim=c(0,200),
     xlab="X Axis", ylab="Y Axis",
     main="Empty Plot")


# 10. Data frame operations
exam_data <- data.frame(
  name=c("Hari","Isha","John","Kiran","Latha"),
  score=c(78,85,92,66,88),
  attempts=c(2,1,1,3,2),
  qualify=c("yes","yes","yes","no","yes")
)

exam_data <- rbind(exam_data,
                   data.frame(name="Manoj",score=72,attempts=2,qualify="no"))

exam_data$grade <- c("B","A","A+","C","A","B")
exam_data <- exam_data[order(-exam_data$score),]
write.csv(exam_data,"exam_data.csv",row.names=FALSE)
print(exam_data)


# 11. Read CSV
data_read <- read.csv("exam_data.csv")
print(data_read)


# 12. Airquality monthly mean
data("airquality")
monthly_avg <- aggregate(cbind(Ozone,Solar.R,Wind,Temp)~Month,
                         data=airquality,mean,na.rm=TRUE)
print(monthly_avg)


# 13. Combine arrays row-wise
v1 <- c(2,4,6)
v2 <- c(8,10,12)
v3 <- c(14,16,18)
combined <- rbind(v1,v2,v3)
print(combined)


# 14. ChickWeight manipulation
data("ChickWeight")
sorted_data <- ChickWeight[order(-ChickWeight$weight),]
print(head(sorted_data))
diet_avg <- aggregate(weight~Diet,ChickWeight,mean)
print(diet_avg)


# 15. Iris EDA
data("iris")
print(dim(iris))
print(summary(iris))
print(sapply(iris[,1:4],sd))
print(quantile(iris$Sepal.Length))
print(aggregate(.~Species,iris,mean))


# 16. USArrests exploration
data("USArrests")
print(summary(USArrests))
print(rownames(USArrests)[which.max(USArrests$Rape)])
print(max(USArrests$Murder))
print(min(USArrests$Murder))
print(cor(USArrests))
hist(USArrests$Murder)


# 17. Titanic dataset
data("Titanic")
titanic_df <- as.data.frame(Titanic)
barplot(table(titanic_df$Class,titanic_df$Survived),
        beside=TRUE, main="Survival vs Class")
barplot(table(titanic_df$Sex,titanic_df$Survived),
        beside=TRUE, main="Survival vs Gender")


# 18. Graphs
a <- c(5,10,15,20,25)
b <- c(2,4,6,8,10)
par(mfrow=c(2,3))
boxplot(a, main="Boxplot")
hist(a, main="Histogram")
barplot(a, main="Barplot")
plot(a, type="l", main="Line Chart")
plot(a,b, main="Scatter Plot")


# 19. Simple Regression
Spend <- c(15,25,35,45,55)
Sales <- c(20,30,40,50,60)
model1 <- lm(Sales~Spend)
print(predict(model1,data.frame(Spend=65)))


# 20. Multiple Regression (ChickWeight)
data("ChickWeight")
model2 <- lm(weight~Time+Diet,data=ChickWeight)
predicted <- predict(model2)
mse <- mean((ChickWeight$weight - predicted)^2)
rmse <- sqrt(mse)
print(mse)
print(rmse)


# 21. Logistic Regression (Iris 80/20 split)
set.seed(123)

iris2 <- subset(iris, Species!="virginica")
iris2 <- droplevels(iris2)

index <- sample(1:nrow(iris2),0.8*nrow(iris2))
train <- iris2[index,]
test <- iris2[-index,]

log_model <- suppressWarnings(
  glm(Species ~ Petal.Length + Petal.Width,
      data=train, family=binomial)
)

prob <- predict(log_model, test, type="response")

pred_class <- ifelse(prob>0.5,"versicolor","setosa")

table(Predicted=pred_class, Actual=test$Species)