##---------------------------Project - 2 : Human Capital Analytics--------------------------------------------------


#      CSDA 6010 Data Analytics Practicum, Fall 2024 
#      Project - 2 : Home Improvement Bank Loan Decision Making Analytics
#      NARAYANDAS SHASHANK VARDHAN - Student id : 4231128
#------------------Data Exploration--------------------------
#Loading the dataset
library(readr)
loan_FHC <- read.csv("loan.csv")
loan_FHC<-as.data.frame(loan_FHC)
# Renaming the BAD variable as ALD_STATUS (Applicant’s Loan Default Status)
library(dplyr)
loan_FHC <- loan_FHC %>%
  rename(ALD_STATUS = BAD )
# Dimensions of the dataset
dim(loan_FHC)
# Preview of the dataset
head(loan_FHC)
#column names of the dataset
colnames(loan_FHC)
#The data types of the variables in the data set
str(loan_FHC)
# The numerical data in the data set
num_loan_FHC <- loan_FHC %>%
  select_if(is.numeric)
head(num_loan_FHC)
# The categorical data in the data set
chr_loan_FHC <- loan_FHC %>%
  select_if(is.character)
head(chr_loan_FHC)
# categories of REASON variable
levels(factor(loan_FHC$REASON))
# categories of JOB variable
levels(factor(loan_FHC$JOB))
# Handling " " (empty strings) in categorical variables like "REASON" and " JOB" with NA
loan_FHC$REASON[loan_FHC$REASON == ""] <- NA
table(loan_FHC$REASON)
loan_FHC$JOB[loan_FHC$JOB == ""] <- NA
table(loan_FHC$REASON)
# Checking Missing Data
colSums(is.na(loan_FHC))
# Percentage of missing values in each variable
colMeans(is.na(loan_FHC)) * 100
# vizualizing the missing data in dataset
library(VIM)
aggr(loan_FHC, prop=FALSE, numbers=TRUE, cex.axis = 0.7, cex.lab = 0.7)
#Handling Missing Data
#Select rows without any missing data for excluding missing data
loan_FHC_compData <- loan_FHC %>%
  filter(!is.na(REASON) & !is.na(JOB) & 
           !is.na(LOAN) & !is.na(MORTDUE) & !is.na(VALUE) & 
           !is.na(YOJ) & !is.na(DEROG) & !is.na(DELINQ) & 
           !is.na(CLAGE) & !is.na(NINQ) & !is.na(CLNO) & !is.na(DEBTINC))
dim(loan_FHC_compData)
#checking for zeros in the data set for specific varaibles.
colSums(loan_FHC_compData[, c("LOAN", "MORTDUE", "JOB", "REASON", "VALUE", "DEBTINC")] == 0)
#Statistical Analysis
# Statistics of variables in dataset
table(loan_FHC_compData$ALD_STATUS)
summary(loan_FHC_compData)
# Change the CLAGE value for 2048 record to 168.2336
loan_FHC_compData$CLAGE[2048] <- 168.2336
loan_FHC_compData$CLAGE[2048]
summary(loan_FHC_compData)
table(loan_FHC_compData$REASON)
table(loan_FHC_compData$JOB)
str(loan_FHC_compData)
# Exploring distribution of each variable using barplots and histograms
barplot(table(loan_FHC_compData$ALD_STATUS), main="FHC Bank Applicants' Loan Default Status", col="aquamarine", xlab="ALD_STATUS", ylab="Loan Applicants'Count")
options(scipen = 1000)
hist(loan_FHC_compData$LOAN, main="FHC Bank Applicants'LOAN Amount", col="darkgrey", xlab="LOAN Amount", ylab="Loan Applicants'Count", breaks=50)
hist(loan_FHC_compData$MORTDUE, main="FHC Bank Applicants' Mortgage Due (MORTDUE)", col="lightcyan", xlab="Mortgage Due", ylab="Loan Applicants'Count", breaks=30)
hist(loan_FHC_compData$VALUE, main="FHC Bank Applicants'Property Value (VALUE)", col="lightcoral", xlab="Property Value", ylab="Loan Applicants'Count", breaks=50)
barplot(table(loan_FHC_compData$REASON), main="FHC Bank Applicants' REASON for Loan", col="lightblue", xlab="REASON", ylab="Loan Applicants'Count")
barplot(table(loan_FHC_compData$JOB), main="FHC Bank Applicants'Occupation(JOB)", col="lightpink", xlab="JOB", ylab="Loan Applicants'Count")
hist(loan_FHC_compData$YOJ, main="FHC Bank Applicants' Years on Job (YOJ)", col="lightgoldenrod", xlab="YOJ in Years",  ylab="Loan Applicants' Count", breaks=50)
barplot(table(loan_FHC_compData$DEROG), main="FHC Bank Applicants' Derogatory Reports (DEROG)", col="lightseagreen", xlab="DEROG", ylab="Loan Applicants'Count")
barplot(table(loan_FHC_compData$DELINQ), main="FHC Bank Applicants' Delinquent in Credit Lines (DELINQ)", col="lightsteelblue", xlab="DELINQ", ylab="Loan Applicants'Count")
hist(loan_FHC_compData$CLAGE, main="FHC Bank Applicants' Credit Line Age in Months (CLAGE)", col="lightgreen", xlab="Age of Oldest Credit Line", ylab="Loan Applicants'Count", breaks=50)
barplot(table(loan_FHC_compData$NINQ), main="FHC Bank Applicants'Recent Credit Inquiries (NINQ)", col="plum", xlab="NINQ", ylab="Loan Applicants'Count")
barplot(table(loan_FHC_compData$CLNO), main="FHC Bank Applicants'Number of Credit Lines (CLNO)", col="paleturquoise", xlab="Number of Credit Lines", ylab="Loan Applicants'Count")
hist(loan_FHC_compData$DEBTINC, main="FHC Bank Applicants'Debt-to-Income Ratio (DEBTINC)", col="orange", xlab="Debt-to-Income Ratio", ylab="Loan Applicants'Count", breaks=100)

#------------------Predictor Analysis--------------------------
# The numerical data in the data set
num_loan_FHC_comp <- loan_FHC_compData %>%
  select_if(is.numeric)
head(num_loan_FHC_comp)
#correlation matrix
cor_matrix_FHC <- cor(num_loan_FHC_comp)
cor_matrix_FHC
# Visualize correlation matrix
library(corrplot)
corrplot(cor_matrix_FHC, method = "color", type = "upper", order = "hclust", tl.col = "coral", tl.srt = 45, addCoef.col = "black", number.cex = 0.7, diag = FALSE)
# THE VISUALIZATION ANALYSIS OF PREDICTOR VARIABLES WITH TARGET VARIABLE
library(ggplot2)
#loan vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = LOAN, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
   labels = c("0" = "Non-default", "1" = "Default"),name = "ALD_STATUS") +
  labs(title = "Density Plot of LOAN by ALD_STATUS", x = "LOAN", y = "Density") +
  theme_minimal() + theme(legend.position = "top")
# MORTDUE vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = MORTDUE, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),labels = c("0" = "Non-default", "1" = "Default"),
  name = "ALD_STATUS") + labs(title = "Density Plot of MORTDUE by ALD_STATUS", x = "MORTDUE", y = "Density") +
  theme_minimal() + theme(legend.position = "bottom")
#VALUE vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = VALUE, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) + scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
   labels = c("0" = "Non-default", "1" = "Default"), name = "ALD_STATUS") +
  labs(title = "Density Plot of VALUE by ALD_STATUS",x = "VALUE", y = "Density") +
  theme_minimal() +theme(legend.position = "bottom")
#YOJ vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = YOJ, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of YOJ by ALD_STATUS",
       x = "YOJ", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#DEROG vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = DEROG, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of DEROG by ALD_STATUS",
       x = "DEROG", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#DELINQ vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = DELINQ, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of DELINQ by ALD_STATUS",
       x = "DELINQ", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#CLAGE vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = CLAGE, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of CLAGE by ALD_STATUS",
       x = "CLAGE", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#NINQ vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = NINQ, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of NINQ by ALD_STATUS",
       x = "NINQ", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#CLNO vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = CLNO, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of CLNO by ALD_STATUS",
       x = "CLNO", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#DEBTINC vs ALD_STATUS
ggplot(loan_FHC_compData, aes(x = DEBTINC, fill = factor(ALD_STATUS))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("0" = "lightblue", "1" = "orange"),
                    labels = c("0" = "Non-default", "1" = "Default"),
                    name = "ALD_STATUS") +
  labs(title = "Density Plot of DEBTINC by ALD_STATUS",
       x = "DEBTINC", y = "Density") +
  theme_minimal() +
  theme(legend.position = "bottom")

#------------------Data Transformation--------------------------
#creating data frame for further use
loan_FHC_Datacomp<-as.data.frame(loan_FHC_compData)

# Covertion of DEROG, DELINQ and NINQ into categorical for handling skewness in data
# Converting DEROG into 3 categories
loan_FHC_Datacomp$DEROG <- ifelse(loan_FHC_Datacomp$DEROG == 0, '0',
                                  ifelse(loan_FHC_Datacomp$DEROG <= 2, '1', '2'))
table(loan_FHC_Datacomp$DEROG)
# Converting DELINQ into 3 categories 
loan_FHC_Datacomp$DELINQ <- ifelse(loan_FHC_Datacomp$DELINQ == 0, '0',
                                   ifelse(loan_FHC_Datacomp$DELINQ <= 2, '1', '2'))
table(loan_FHC_Datacomp$DELINQ)
# Converting NINQ into 3 categories
loan_FHC_Datacomp$NINQ <- ifelse(loan_FHC_Datacomp$NINQ == 0, '0',
                                 ifelse(loan_FHC_Datacomp$NINQ <= 2, '1', '2'))
table(loan_FHC_Datacomp$NINQ)

# Converting categorical variables to factors
loan_FHC_Datacomp$DEROG <- as.factor(loan_FHC_Datacomp$DEROG)
loan_FHC_Datacomp$DELINQ <- as.factor(loan_FHC_Datacomp$DELINQ)
loan_FHC_Datacomp$NINQ <- as.factor(loan_FHC_Datacomp$NINQ)
loan_FHC_Datacomp$REASON <- as.factor(loan_FHC_Datacomp$REASON)
loan_FHC_Datacomp$JOB <- as.factor(loan_FHC_Datacomp$JOB)

#------------------Data Partitioning --------------------------
str(loan_FHC_Datacomp)
set.seed(123)
index_compdata <- sample(1:nrow(loan_FHC_Datacomp), size = 0.6 * nrow(loan_FHC_Datacomp))
train_comp <- loan_FHC_Datacomp[index_compdata, ]
test_comp <- loan_FHC_Datacomp[-index_compdata, ]
dim(train_comp)
dim(test_comp)
table(train_comp$ALD_STATUS)
table(test_comp$ALD_STATUS)

#------------------MODELING ----------------------------------------------------
#------------------Model1 LR with imblanced data --------------------------

lr_model_comp <- glm(ALD_STATUS ~ ., data = train_comp, family = binomial)
summary(lr_model_comp)
predicted_probs_comp <- predict(lr_model_comp, newdata = test_comp, type = "response")

# Convert probabilities to class labels (0, 1) using a 0.5 threshold
predicted_classes_comp <- ifelse(predicted_probs_comp > 0.5, 1, 0)

# Confusion matrix to evaluate model performance
library(caret)
confusionMatrix(factor(predicted_classes_comp, levels = c(0, 1)), 
                factor(test_comp$ALD_STATUS, levels = c(0, 1)), 
                positive = "1")

#------------------Model2 LR with ROSE blanced data --------------------------
library(ROSE)
# Applying ROSE to create a balanced dataset on the training set
train_rose <- ROSE(ALD_STATUS ~ ., data = train_comp, seed = 123)$data
# Checking the distribution in the oversampled data
table(train_rose$ALD_STATUS)
# Build the Logistic Regression model using the ROSE-balanced training data
lr_model_rose <- glm(ALD_STATUS ~ ., data = train_rose, family = binomial)
summary(lr_model_rose)
coeff_rose <- summary(lr_model_rose)$coefficients

#the absolute value of coefficients to get variable importance
var_importance_rose <- abs(coeff_rose[, "Estimate"])
var_importance_rose
# Create a bar plot for variable importance
barplot(var_importance_rose,names.arg = rownames(coeff_rose),col = "lightblue", main = "Variable Importance Plot",ylab = "Importance (Absolute Coefficients)",las = 2) 
# Predicting the rose model on test set
predicted_probs_rose <- predict(lr_model_rose, newdata = test_comp, type = "response")
predicted_probs_rose
# Convert probabilities to class labels (0, 1) using a 0.5 threshold
predicted_classes_rose <- ifelse(predicted_probs_rose > 0.5, 1, 0)
# Confusion matrix to evaluate model performance
confusionMatrix(factor(predicted_classes_rose, levels = c(0, 1)),factor(test_comp$ALD_STATUS, levels = c(0, 1)), positive = "1")
#------------------Model 3 Kmeans Clustering ----------------------------------------------------
# Load necessary libraries
library(ggplot2)
library(dplyr)
library(stats)
str(loan_FHC_compData)
#Spliting the dataset into two based on ALD_STATUS
data_status_1 <- loan_FHC_compData %>% filter(ALD_STATUS == 1)
data_status_0 <- loan_FHC_compData %>% filter(ALD_STATUS == 0)
#Selecting only numerical columns (excluding ALD_STATUS) for both datasets
kmeans_data_1 <- data_status_1 %>% select_if(is.numeric) %>% select(-ALD_STATUS)
kmeans_data_0 <- data_status_0 %>% select_if(is.numeric) %>% select(-ALD_STATUS)
# Rescaling the data
kmeans_data_1_scaled <- scale(kmeans_data_1)
kmeans_data_0_scaled <- scale(kmeans_data_0)
# Checking the ideal number of clusters for each dataset
wss <- function(data, k) {kmeans(data, centers = k, nstart = 10)$tot.withinss}
k_values <- 1:10
# For ALD_STATUS = 1
wss_values_1 <- sapply(k_values, wss, data = kmeans_data_1_scaled)
wss_values_1
# For ALD_STATUS = 0
wss_values_0 <- sapply(k_values, wss, data = kmeans_data_0_scaled)
wss_values_0
# Elbow plot for ALD_STATUS = 1
plot(k_values, wss_values_1, type = "b", pch = 19, frame = FALSE, 
     xlab = "Number of clusters (k)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Method for ALD_STATUS = 1")
# Elbow plot for ALD_STATUS = 0
plot(k_values, wss_values_0, type = "b", pch = 19, frame = FALSE, 
     xlab = "Number of clusters (k)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Method for ALD_STATUS = 0")
# Applying KMeans Clustering
set.seed(123)
library(cluster)
# Perform K-means clustering for ALD_STATUS = 1 
loan_FHC_clusters_1 <- kmeans(kmeans_data_1_scaled, centers = 3)
set.seed(123)
# Perform K-means clustering for ALD_STATUS = 0 
loan_FHC_clusters_0 <- kmeans(kmeans_data_0_scaled, centers = 3)
#cluster size
loan_FHC_clusters_1$size
loan_FHC_clusters_0$size
#cluster centers
loan_FHC_clusters_1$centers 
loan_FHC_clusters_0$centers  

#Cluster Vizualization of the both datasets
par(mar=c(4, 4, 4, 2))

myColors <- c("darkblue", "red", "green", "brown", "pink","purple", "yellow", "orange", "cyan", "magenta")
# Barplot for ALD_STATUS = 1
barplot(t(loan_FHC_clusters_1$centers), beside = TRUE, xlab = "Cluster", 
        ylab = "Value", col = myColors, main = "Cluster Vizualization for ALD_STATUS = 1",
        names.arg = c("Low Risk\nDefaulters", "Moderate Risk\nDefaulters", "High Risk\nComplex Defaulters"))
legend("topleft", ncol = 2, legend = colnames(kmeans_data_1_scaled), fill = myColors)

# Barplot for ALD_STATUS = 0
barplot(t(loan_FHC_clusters_0$centers), beside = TRUE, xlab = "Cluster", 
        ylab = "Value", col = myColors,  main = "Cluster Centers for ALD_STATUS = 0",
        names.arg = c("Cautious\nReliable\nBorrowers", "Property-focused\nReliable\nBorrowers", "High-Value\nStable\nBorrowers"))
legend("topleft", ncol = 2, legend = colnames(kmeans_data_0_scaled), fill = myColors)

