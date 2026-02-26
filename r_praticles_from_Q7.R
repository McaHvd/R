#write a progeam to take inpu from user and display it 

name <- readline("Enter the Name \n")

age <- readline("Enter the Age \n")
cat(name)
cat(age)

#write r prog to create seq of 20-50 find mean of 20-60 and sum 0f 541-91

nos_20_50 <- 20:50
nos_20_50

nos_20_60 <- 20:60
mean(nos_20_60)

nos_51_91 <- 51:91
sum(nos_51_91)


#Q3

marks <- c(12, 56, 40, 23, 2)
name <- c("hindi", "marathi", "maths", "SST", "English")
barplot(
	marks,
	names.arg =names	
)


#Q4 unique elements

unq <- c(12, 56, 40, 23, 2, 55, 2, 40, 12, 36, 23)
unique(unq)


#Q5 multiply 2 vectors

n1 <- c(1,2,3)
n2 <- c(4,5,6)

n1*n2

#Q6 

finalList <- c(vector(1,2,2), matrix(
	c(1,2,3,4,5,6,7),
	nrows=3,
	ncol=3,
	byrow = TRUE
	)
)

#R praticles from Q7

#Write a R program to create a list containing a vector, a matrix and a list and give names to the elements in the list. Access the first and second element of the list.
 
newList <- list("vector" = c(1,2,3), "Matrix" = matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2), "list" = list("a","b","c"))
newList[vector]

#Q 8.Write a R program to create a list containing a vector, a matrix and a list and remove the second element.

newList <- list( c(1,2,3),matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2), list("a","b","c"))
newList[-2] 

#Q9 Write a R program to merge two given lists into one list.

list1 <- list(1,2,3)
list2 <- list(4,5,6)
merged_list <- c(list1, list2)


#Q 10 Write a R program to assign new names "a", "b" and "c" to the elements of a given list.

newList <- list("a" = 1, "b" = 2, "c" = 3)
newList


#Q11 Write a R program to create an empty data frame.

newDF <- data.frame()
newDF

#Q12 Write a R program to create a data frame from four given vectors.

v1 <- unlist(strsplit(readline("Enter the first vector(labels):  "), " "))
v2 <- unlist(strsplit(readline("Enter the second vector(rec-1):  "), " "))
v3 <- unlist(strsplit(readline("Enter the third vector(rec-2):  "), " "))
v4 <- unlist(strsplit(readline("Enter the fourth vector(rec-3): "), " "))

newDF <- data.frame(
	subjects=v1,
	marks1=v2,
	marks2=v3,
	marks3=v4
)

#Q13 Write a R program to create a data frame using two given vectors and display the duplicated elements and unique rows of the said data frame.

v1 <- unlist(strsplit(readline("Enter the First vector(rec-1):  "), " "))
v2 <- unlist(strsplit(readline("Enter the Second vector(rec-2):  "), " "))

DataFrame<- data.frame(
	first = v1,
	second = v2
)
cat("unique First", unique(DataFrame$first),"\n unique Second", unique(DataFrame$second))

cat("Duplicate First", duplicated(DataFrame$first),"\n duplicated Second", duplicated(DataFrame$second))


#Q14 Write a R program to save the information of a data frame in a file and display the information of the file.

write.csv(newDF, file = "Subjects.csv", row.names = FALSE)
NEWDF <- read.csv("Subjects.csv")
NEWDF


#Q 15 Write a R program to create an ordered factor from data consisting of the names of months.

months <- factor(c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct","nov", "dec"))


#Q 16 Write R program to find whether given number is positive or negative.

number <- as.integer(readline("Enter the number to check: "))

if(number > 0){
	cat(number," is Positive")
}else{
		cat(number," is negative")
}

#Q 17 Write R program to read number and print corresponding day name in a week


week <- c("mon", "tue", "wed", "thu", "fri", "sat")
dayNo <- as.integer(readline("Enter the number to check: "))
if(dayNo > 6 && dayNo< 0){
	cat("invalid day No")
}else{
	cat(week[dayNo],"\n")
}


#Q 18 Create a Matrix using R and Perform the operations addition, subtraction, multiplication.

matrix1 <-matrix(c(1, 2,3,4,5,6,7,8,9), nrow = 3, ncol = 3)
matrix2 <-matrix(c(1, 2,3,4,5,6,7,8,9), nrow = 3, ncol = 3)

matrix1 + matrix2
matrix1 - matrix2
matrix1 * matrix2


#Q 19 Using R import the data from Excel/.CSV file and find mean, median, mode, quartiles.

months <- read.csv("months.csv")
Mean <- mean(months$jan, na.rm = FALSE)
Med <- median(months$jan, na.rm = FALSE)
Quart <- quantile(months$jan, probs = c(0.25, 0.5, 0.75)) 

get_mode <- function(x) {
  # Remove NA values for calculation
  x <- x[!is.na(x)]
  uniq_x <- unique(x)
  uniq_x[which.max(tabulate(match(x, uniq_x)))]
}
Mode <- get_mode(months$jan)
print(Mean)
print(Med)
print(Quart)
print(Mode)

#Q 20 Using R import the data from Excel/.CSV file and find standard deviation, variance and co-variance.

months <- read.csv("months.csv")
SD <- sd(months$feb)
VAR <- var(months$feb)
COV <- cov(months$jan, months$feb)

print(SD)
print(VAR)
print(COV)

#Q 21 Write a R program to count the number of NA values in a data frame column.
newDF <- c("1","3","4","5",NA,NA,"7")
total_number_of_na <- sum(is.na(newDF))
print(total_number_of_na)

#Q 22 Write a R program to call the (built-in) dataset air quality. Remove the variables 'Solar.R' and 'Wind' and display the data frame.


data("airquality")
head(airquality)
airquality[, -c(1,2)]



#Q 23 Write a R program to compare two data frames to find the row(s) in first data frame that are not present in second data frame

firstDF <- data.frame(
	feb = months$feb
)
secondDF <- data.frame(
	feb = months$jan
)
print(firstDF)


merged_df <- merge(firstDF, secondDF, by = names(firstDF), all.x = TRUE, all.y = TRUE)
rows_not_in_df2_base <- firstDF[!(firstDF$feb%in% secondDF$feb), ]
print(rows_not_in_df2_base )

#Q 24 Write a R program to create a factor corresponding to height of women data set, which contains height and weights for a sample of women.

height_factor <- cut(women$height, breaks = 3)
height_factor

#Q25 
newVector <- c(1,2,3,4,5)
print(newVector[length(newVetor)])

#Q 26 Write an R program to sort a Vector in ascending and descending order.
newVector <- c(2,1,5,4,3,7,10,9,6,8)
cat("Ascending sorted",sort(newVector))
cat("Descending sorted",sort(newVector), decreasing=TRUE)

#Q 27 Write an R program to extract first 10 English letter in lower case and last 10 letters in upper case and extract letters between 22nd to 24th letters in upper case.

first10 <- letters[0:10]
print(first10)
second10 <- LETTERS[17:26]
print(second10)
third <- LETTERS[22: 24]
print(third)


#Q 28 Write an R Program to calculate Decimal into binary of a given number.
decimalValue <- 74
binarry<-as.integer(rev(intToBits(decimalValue)))
print(binnary)

#Q 29 Write an R program to convert a given matrix to a list and print list in ascending order.

newMatrix <- matrix(c(1,4,3,7,5,6), nrow=2, ncol=3)
newList <- sort(unlist(as.list(newMatrix)))
newList


#Q30 Write an R program to create Data frames which contain details of 5 employees and display the details in ascending order.

employeeDF <- data.frame(
	c(1,2,3,4,5),
	c("A","B","C","D","E")
)
colnames(employeeDF) <- c("ID", "NAME")

print(sort(unlist(employeeDF)))
 
#Q 31 Consider the inbuilt iris dataset i) Create a variable “y” and attach to it the output attribute of the “iris”dataset .ii) Create a barplot to break down your output attribute. iii) Create a density plot matrix for each attribute by class value.
y <-iris["Species"]

plot(y, 
     main = "Breakdown of Iris Species", 
     xlab = "Species", 
     ylab = "Frequency", 
     col = c("skyblue", "orange", "lightgreen"))


#density


# 1. Define the numeric attributes (columns 1 to 4)
attributes <- colnames(iris)[1:4]
colors <- c("red", "blue", "green")
species_list <- levels(iris$Species)

# 2. Set up the plotting grid (2 rows, 2 columns)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))

# 3. Loop through each attribute to create the density plots
for (attr in attributes) {
  
  # Calculate density for the first species to initialize the plot
  d1 <- density(iris[iris$Species == species_list[1], attr])
  d2 <- density(iris[iris$Species == species_list[2], attr])
  d3 <- density(iris[iris$Species == species_list[3], attr])
  
  # Plot the first density curve
  plot(d1, main = attr, xlab = "Value", col = colors[1], 
       lwd = 2, ylim = c(0, max(d1$y, d2$y, d3$y)))
  
  # Add the other two species to the same plot
  lines(d2, col = colors[2], lwd = 2)
  lines(d3, col = colors[3], lwd = 2)
  
  # Optional: Add a small legend to the first plot
  if (attr == attributes[1]) {
    legend("topright", legend = species_list, col = colors, lty = 1, cex = 0.7)
  }
}

# Reset the plotting layout to default
par(mfrow = c(1, 1))


