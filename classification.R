# Section 1: SETUP

set.seed(6100)

# Section 2: IMPORT AND DATA QUALITY CHECKS

credit <- read.csv("credit.csv")
head(credit)
dim(credit)
names(credit)
str(credit)
summary(credit)

# Missing values

sum(is.na(credit))
colSums(is.na(credit))

# Duplicates

sum(duplicated(credit))
sum(duplicated(credit$ID))

# Section 3: EXPLORATORY DATA ANALYSIS

# Renaming response variable

names(credit)[25] <- "default"

# Frequency table

table(credit$default)

# Percentage distribution

prop.table(table(credit$default)) * 100

# Bar chart of default status
barplot(table(credit$default),
main = "Distribution of Credit Card Default",
names.arg = c("No Default", "Default"),
col = c("cyan", "salmon"),
xlab = "Default Status",
ylab = "Number of Clients")
dir.create("Graphs")

# Credit limit by default status

tapply(credit$LIMIT_BAL, credit$default, summary)
boxplot(LIMIT_BAL ~ default,
data = credit,
main = "Credit Limit by Default Status",
names = c("No Default", "Default"),
col = c("red", "turquoise"),
xlab = "Default Status",
ylab = "Credit Limit (NT$)")

# Age by default status

tapply(credit$AGE, credit$default, summary)
boxplot(AGE ~ default,
data = credit,
main = "Age by Default Status",
names = c("No Default", "Default"),
col = c("blue4", "pink"),
xlab = "Default Status",
ylab = "Age (Years)")

# Repayment history and default status

repayment_table <- table(credit$PAY_0, credit$default)
repayment_table
round(prop.table(repayment_table, 1) * 100, 2)
barplot(t(prop.table(repayment_table, 1)),
main = "Default Status by Repayment History",
xlab = "Repayment Status",
ylab = "Proportion of Clients",
col = c("brown", "yellow"),
legend.text = c("No Default", "Default"),
args.legend = list(x = "topright", cex = 0.8),
ylim = c(0, 1.25))

# Education and default status

education_table <- table(credit$EDUCATION, credit$default)
education_table
round(prop.table(education_table, 1) * 100, 2)
barplot(t(prop.table(education_table, 1)),
main = "Default Status by Education Level",
xlab = "Education Level",
ylab = "Proportion of Clients",
col = c("brown", "yellow"),
legend.text = c("No Default", "Default"),
args.legend = list(x = "topright", cex = 0.8),
ylim = c(0, 1.25))

# Section 4: DATA PREPARATION

# Creating a copy of the original data set

credit_clean <- credit

# Remove the ID variable

credit_clean$ID <- NULL

# Check dimensions

dim(credit_clean)

# Check variable names

names(credit_clean)

# Check original categories

table(credit_clean$EDUCATION)
table(credit_clean$MARRIAGE)

# Re code education categories

credit_clean$EDUCATION[credit_clean$EDUCATION %in% c(0, 5, 6)] <- 4

# Re code marriage categories

credit_clean$MARRIAGE[credit_clean$MARRIAGE == 0] <- 3

# Checking updated categories

table(credit_clean$EDUCATION)
table(credit_clean$MARRIAGE)

# Converting categorical variables into factors

credit_clean$SEX <- as.factor(credit_clean$SEX)
credit_clean$EDUCATION <- as.factor(credit_clean$EDUCATION)
credit_clean$MARRIAGE <- as.factor(credit_clean$MARRIAGE)
credit_clean$PAY_0 <- as.factor(credit_clean$PAY_0)
credit_clean$default <- as.factor(credit_clean$default)

# Checking the updated data structure

str(credit_clean)

# Final data preparation checks

dim(credit_clean)
sum(is.na(credit_clean))
summary(credit_clean)
table(credit_clean$default)
prop.table(table(credit_clean$default)) * 100

# Section 5: SPLITTING THE DATASET

set.seed(6100)

# Separating the observations by default status

no_default <- which(credit_clean$default == 0)
default <- which(credit_clean$default == 1)

# Randomly shuffling observations

no_default <- sample(no_default)
default <- sample(default)

# Training indices

train_index <- c(no_default[1:14018],
default[1:3982])

# Validation indices

validation_index <- c(no_default[14019:18691],
default[3983:5309])

# Testing indices

test_index <- c(no_default[18692:23364],
default[5310:6636])

# Creating the data sets

train <- credit_clean[train_index, ]
validation <- credit_clean[validation_index, ]
test <- credit_clean[test_index, ]

# Check the dimensions 

dim(train)
dim(validation)
dim(test)

# Check the class distributions 

prop.table(table(train$default)) * 100
prop.table(table(validation$default)) * 100
prop.table(table(test$default)) * 100

# Check for overlapping observations

length(intersect(train_index, validation_index))
length(intersect(train_index, test_index))
length(intersect(validation_index, test_index))

# Check total number of observations

nrow(train) + nrow(validation) + nrow(test)

# Section 6: LOGISTIC REGRESSION

# Fitting logistic regression model

logistic_model <- glm(default ~ ., data = train, family = binomial)

# Model summary

summary(logistic_model)

# Check the model convergence

logistic_model$converged

# Calculate odds ratios

odds_ratios <- exp(coef(logistic_model))
round(odds_ratios, 4)

# Extract the statistically significant coefficients

logistic_summary <- summary(logistic_model)$coefficients
logistic_summary[logistic_summary[, 4] < 0.05, ]
drop1(logistic_model, test = "Chisq")

# Predict probabilities using validation data

logistic_prob <- predict(logistic_model, newdata = validation, type = "response")

# View first six predicted probabilities

head(logistic_prob)

# Summary of predicted probabilities

summary(logistic_prob)

# Convert probabilities into predicted classes

logistic_pred <- ifelse(logistic_prob >= 0.5, 1, 0)

# Confusion matrix

logistic_cm <- table(Actual = validation$default, Predicted = logistic_pred)
logistic_cm

# Extract confusion matrix values

TN <- logistic_cm[1, 1]
FP <- logistic_cm[1, 2]
FN <- logistic_cm[2, 1]
TP <- logistic_cm[2, 2]

# Accuracy

logistic_accuracy <- (TP + TN) / sum(logistic_cm)

# Sensitivity

logistic_sensitivity <- TP / (TP + FN)

# Specificity

logistic_specificity <- TN / (TN + FP)

# Balanced accuracy

logistic_balanced <- (logistic_sensitivity + logistic_specificity) / 2

# Display results as percentages

round(logistic_accuracy * 100, 2)
round(logistic_sensitivity * 100, 2)
round(logistic_specificity * 100, 2)
round(logistic_balanced * 100, 2)

install.packages("pROC")
library(pROC)

# ROC curve and AUC

logistic_roc <- roc(validation$default, logistic_prob, levels = c("0", "1"), direction = "<")
logistic_auc <- auc(logistic_roc)
logistic_auc

# Plot ROC curve

plot(logistic_roc,
main = "ROC Curve for Logistic Regression",
col = "maroon",
lwd = 2,
legacy.axes = TRUE,
print.auc = TRUE,
identity = TRUE,
identity.col = "green3",
identity.lty = 2)

options(scipen = 999)

library(MASS)

# Section 7: LINEAR DISCRIMINANT ANALYSIS

# Fit LDA model

lda_model <- lda(default ~ .,  data = train)
lda_model

# Predict using validation data

lda_predictions <- predict(lda_model, newdata = validation)

# Predicted probabilities of default

lda_prob <- lda_predictions$posterior[, 2]
head(lda_prob)

# Predicted classes

lda_pred <- lda_predictions$class

# LDA confusion matrix

lda_cm <- table(Actual = validation$default, Predicted = lda_pred)
lda_cm

# Extract confusion matrix values

TN <- lda_cm[1, 1]
FP <- lda_cm[1, 2]
FN <- lda_cm[2, 1]
TP <- lda_cm[2, 2]

# Accuracy

lda_accuracy <- (TP + TN) / sum(lda_cm)

# Sensitivity

lda_sensitivity <- TP / (TP + FN)

# Specificity

lda_specificity <- TN / (TN + FP)

# Balanced accuracy

lda_balanced <- (lda_sensitivity + lda_specificity) / 2

# Display results as percentages

round(lda_accuracy * 100, 2)
round(lda_sensitivity * 100, 2)
round(lda_specificity * 100, 2)
round(lda_balanced * 100, 2)

# ROC curve and AUC

lda_roc <- roc(validation$default,  lda_prob, levels = c("0", "1"), direction = "<")
lda_auc <- auc(lda_roc)
lda_auc

# Plot ROC curve

plot(lda_roc,
main = "ROC Curve for LDA",
col = "darkblue",
lwd = 2,
legacy.axes = TRUE,
print.auc = TRUE,
identity = TRUE,
identity.col = "green",
identity.lty = 2)

install.packages(c("rpart", "rpart.plot"))

library(rpart)
library(rpart.plot)

# Section 8: DECISION TREE

# Fit decision tree model

set.seed(6100)

tree_model <- rpart(default ~ .,  data = train, method = "class")

# View decision tree

tree_model

# Check complexity parameters

printcp(tree_model)

# Plot decision tree

rpart.plot(tree_model,
main = "Decision Tree for Credit Card Default",
type = 2,
extra = 104,
fallen.leaves = TRUE,
box.palette = "Blues")

# Predict default probabilities

tree_prob <- predict(tree_model, newdata = validation, type = "prob")[, 2]
head(tree_prob)

# Predict classes

tree_pred <- predict(tree_model,  newdata = validation, type = "class")

# Confusion matrix

tree_cm <- table(Actual = validation$default, Predicted = tree_pred)
tree_cm

# Extract confusion matrix values

TN <- tree_cm[1, 1]
FP <- tree_cm[1, 2]
FN <- tree_cm[2, 1]
TP <- tree_cm[2, 2]

# Accuracy

tree_accuracy <- (TP + TN) / sum(tree_cm)

# Sensitivity

tree_sensitivity <- TP / (TP + FN)

# Specificity

tree_specificity <- TN / (TN + FP)

# Balanced accuracy

tree_balanced <- (tree_sensitivity + tree_specificity) / 2

# Display results as percentages

round(tree_accuracy * 100, 2)
round(tree_sensitivity * 100, 2)
round(tree_specificity * 100, 2)
round(tree_balanced * 100, 2)

# ROC curve and AUC

tree_roc <- roc(validation$default, tree_prob, levels = c("0", "1"), direction = "<")
tree_auc <- auc(tree_roc)
tree_auc

# Plot ROC curve

plot(tree_roc,
 main = "ROC Curve for Decision Tree",
col = "darkred",
lwd = 2,
legacy.axes = TRUE,
print.auc = TRUE,
identity = TRUE,
identity.col = "green",
identity.lty = 2)

# Adjust decision tree complexity

set.seed(6100)
tree_tuned <- rpart(default ~ ., data = train, method = "class", control = rpart.control(cp = 0.001))

# Check complexity parameters

printcp(tree_tuned)

# Plot adjusted decision tree

rpart.plot(tree_tuned,
main = "Adjusted Decision Tree",
type = 2,
extra = 104,
fallen.leaves = TRUE,
box.palette = "Blues")

# Predicted probabilities

tuned_prob <- predict(tree_tuned, newdata = validation, type = "prob")[, 2]

# Predicted classes

tuned_pred <- predict(tree_tuned, newdata = validation, type = "class")

# Confusion matrix

tuned_cm <- table(Actual = validation$default, Predicted = tuned_pred)
tuned_cm

# Calculate AUC

tuned_roc <- roc(validation$default, tuned_prob, levels = c("0", "1"), direction = "<")
auc(tuned_roc)

# Extract confusion matrix values

TN <- tuned_cm[1, 1]
FP <- tuned_cm[1, 2]
FN <- tuned_cm[2, 1]
TP <- tuned_cm[2, 2]

# Performance metrics

tuned_accuracy <- (TP + TN) / sum(tuned_cm)
tuned_sensitivity <- TP / (TP + FN)
tuned_specificity <- TN / (TN + FP)
tuned_balanced <- (tuned_sensitivity +  tuned_specificity) / 2

# Display results

round(tuned_accuracy * 100, 2)
round(tuned_sensitivity * 100, 2)
round(tuned_specificity * 100, 2)
round(tuned_balanced * 100, 2)
auc(tuned_roc)

# Plot adjusted decision tree ROC curve

plot(tuned_roc,
main = "ROC Curve for Adjusted Decision Tree",
col = "darkred",
lwd = 2,
legacy.axes = TRUE,
print.auc = TRUE,
identity = TRUE,
identity.col = "green",
identity.lty = 2)

# Section 9: DEEP NEURAL NETWORK

# Convert predictors into numerical matrices

x_train <- model.matrix(default ~ ., data = train)[, -1]
x_validation <- model.matrix(default ~ ., data = validation)[, -1]
x_test <- model.matrix(default ~ ., data = test)[, -1]

# Convert response variable into numeric values

y_train <- as.numeric(as.character(train$default))
y_validation <- as.numeric(as.character(validation$default))
y_test <- as.numeric(as.character(test$default))

# Check predictor dimensions

dim(x_train)
dim(x_validation)
dim(x_test)

# Check response variables

table(y_train)
table(y_validation)
table(y_test)

# Standardise training predictors

x_train_scaled <- scale(x_train)

# Store training means and standard deviations

train_mean <- attr(x_train_scaled, "scaled:center")
train_sd <- attr(x_train_scaled, "scaled:scale")

# Standardise validation predictors

x_validation_scaled <- scale(x_validation,center = train_mean, scale = train_sd)

# Standardise testing predictors

x_test_scaled <- scale(x_test, center = train_mean, scale = train_sd)

# Check column means

round(colMeans(x_train_scaled), 4)

# Check standard deviations

round(apply(x_train_scaled, 2, sd), 4)

# Check missing values

sum(is.na(x_train_scaled))
sum(is.na(x_validation_scaled))
sum(is.na(x_test_scaled))

install.packages("keras3")
keras3::install_keras(backend = "tensorflow")
library(keras3)

# Build deep neural network

set_random_seed(6100)

dnn_model <- keras_model_sequential(input_shape = c(35)) |>
layer_dense(units = 32, activation = "relu") |>
layer_dense(units = 16, activation = "relu") |>
layer_dense(units = 1, activation = "sigmoid")

# View model structure

summary(dnn_model)

# Compile neural network

dnn_model |> compile(
optimizer = optimizer_adam(learning_rate = 0.001),
loss = "binary_crossentropy",
metrics = c("accuracy"))

# Early stopping to reduce overfitting

early_stop <- callback_early_stopping(
monitor = "val_loss",
patience = 5,
restore_best_weights = TRUE)

# Train neural network

set_random_seed(6100)

history <- dnn_model |> fit( x = x_train_scaled,
y = y_train,
epochs = 50,
batch_size = 64,
validation_data = list(x_validation_scaled, y_validation), callbacks = list(early_stop), verbose = 1)

# Save trained neural network

keras3::save_model(dnn_model, "dnn_model.keras")

# Save training history

saveRDS(history, "dnn_history.rds")

# Plot training history

plot(history)

# Predict default probabilities

dnn_prob <- as.numeric(predict(dnn_model, x_validation_scaled))
head(dnn_prob)

# Convert probabilities into predicted classes

dnn_pred <- ifelse(dnn_prob >= 0.5, 1, 0)

# Confusion matrix

dnn_cm <- table(Actual = y_validation, Predicted = dnn_pred)
dnn_cm

# Extract confusion matrix values

TN <- dnn_cm[1, 1]
FP <- dnn_cm[1, 2]
FN <- dnn_cm[2, 1]
TP <- dnn_cm[2, 2]

# Performance metrics

dnn_accuracy <- (TP + TN) / sum(dnn_cm)
dnn_sensitivity <- TP / (TP + FN)
dnn_specificity <- TN / (TN + FP)
dnn_balanced <- (dnn_sensitivity + dnn_specificity) / 2

# Display results

round(dnn_accuracy * 100, 2)
round(dnn_sensitivity * 100, 2)
round(dnn_specificity * 100, 2)
round(dnn_balanced * 100, 2)

# Neural network ROC curve and AUC

dnn_roc <- roc(y_validation, dnn_prob, levels = c(0, 1), direction = "<")
dnn_auc <- auc(dnn_roc)
dnn_auc

# Plot neural network ROC curve

plot(1 - dnn_roc$specificities,
dnn_roc$sensitivities,
type = "l",
main = "ROC Curve for Deep Neural Network",
xlab = "1 - Specificity",
ylab = "Sensitivity",
col = "darkgreen",
lwd = 2,
xlim = c(0, 1),
ylim = c(0, 1))
abline(a = 0, b = 1, col = "green", lty = 2)
text(0.6, 0.45, labels = sprintf("AUC: %.4f", dnn_auc),
col = "darkgreen")

# Final validation results

dnn_cm
round(dnn_accuracy * 100, 2)
round(dnn_sensitivity * 100, 2)
round(dnn_specificity * 100, 2)
round(dnn_balanced * 100, 2)
round(as.numeric(dnn_auc), 4)

# Section 10: FINAL MODEL EVALUATION

# Logistic regression

logistic_test_prob <- predict(logistic_model, newdata = test, type = "response")
logistic_test_pred <- ifelse(logistic_test_prob >= 0.5, 1, 0)

# Linear discriminant analysis

lda_test <- predict(lda_model, newdata = test)
lda_test_prob <- lda_test$posterior[, 2]
lda_test_pred <- lda_test$class

# Adjusted decision tree

tree_test_prob <- predict(tree_tuned, newdata = test, type = "prob")[, 2]
tree_test_pred <- ifelse(tree_test_prob >= 0.5, 1, 0)

# Save predictions

classical_predictions <- data.frame( Actual = y_test,
Logistic = logistic_test_prob, LDA = lda_test_prob, Decision_Tree = tree_test_prob)
write.csv(classical_predictions, "classical_predictions.csv", row.names = FALSE)
dim(classical_predictions)
sum(is.na(classical_predictions))

# Deep neural network

dnn_test_prob <- as.numeric( predict(dnn_model, x_test_scaled, batch_size = 64, verbose = 0))

# Save neural network predictions

saveRDS(dnn_test_prob, "dnn_test_predictions.rds")

# Predicted classes

dnn_test_pred <- ifelse(dnn_test_prob >= 0.5, 1, 0)
length(dnn_test_prob)
sum(is.na(dnn_test_prob))

# Final confusion matrices

# Logistic regression

logistic_test_cm <- table(Actual = test$default, Predicted = logistic_test_pred)
logistic_test_cm

# Linear discriminant analysis

lda_test_cm <- table(Actual = test$default, Predicted = lda_test_pred)
lda_test_cm

# Decision tree

tree_test_cm <- table(Actual = test$default, Predicted = tree_test_pred)
tree_test_cm

# Deep neural network

dnn_test_cm <- table(Actual = y_test, Predicted = dnn_test_pred)
dnn_test_cm

# Function to calculate performance metrics

performance <- function(cm) {
TN <- cm[1, 1]
FP <- cm[1, 2]
FN <- cm[2, 1]
TP <- cm[2, 2]
accuracy <- (TP + TN) / sum(cm)
sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)
balanced_accuracy <- (sensitivity + specificity) / 2
return(c(Accuracy = accuracy,
Sensitivity = sensitivity,
Specificity = specificity,
Balanced_Accuracy = balanced_accuracy))}

# Calculate results for each model

logistic_results <- performance(logistic_test_cm)
lda_results <- performance(lda_test_cm)
tree_results <- performance(tree_test_cm)
dnn_results <- performance(dnn_test_cm)

# Display percentages

round(logistic_results * 100, 2)
round(lda_results * 100, 2)
round(tree_results * 100, 2)
round(dnn_results * 100, 2)

# Calculate ROC curves using testing data

logistic_test_roc <- roc(y_test, logistic_test_prob, levels = c(0, 1), direction = "<")
lda_test_roc <- roc(y_test, lda_test_prob, levels = c(0, 1), direction = "<")
tree_test_roc <- roc(y_test, tree_test_prob, levels = c(0, 1), direction = "<")
dnn_test_roc <- roc(y_test, dnn_test_prob, levels = c(0, 1), direction = "<")

# Calculate AUC values

logistic_test_auc <- as.numeric(auc(logistic_test_roc))
lda_test_auc <- as.numeric(auc(lda_test_roc))
tree_test_auc <- as.numeric(auc(tree_test_roc))
dnn_test_auc <- as.numeric(auc(dnn_test_roc))

# Display AUC values

round(logistic_test_auc, 4)
round(lda_test_auc, 4)
round(tree_test_auc, 4)
round(dnn_test_auc, 4)

# Create model comparison table

model_comparison <- data.frame(
Model = c("Logistic Regression",
"LDA",
"Decision Tree",
"Deep Neural Network"),
Accuracy = round(c(logistic_results[1],
lda_results[1],
tree_results[1],
dnn_results[1]) * 100, 2),
Sensitivity = round(c(logistic_results[2],
lda_results[2],
tree_results[2],
dnn_results[2]) * 100, 2),
Specificity = round(c(logistic_results[3],
lda_results[3],
tree_results[3],
dnn_results[3]) * 100, 2),
Balanced_Accuracy = round(c(logistic_results[4],
lda_results[4],
tree_results[4],
dnn_results[4]) * 100, 2),
AUC = round(c(logistic_test_auc,
lda_test_auc,
tree_test_auc,
dnn_test_auc), 4))

# Display comparison table

model_comparison

# Save comparison table

write.csv(model_comparison,
"model_comparison.csv",
row.names = FALSE)

# Combined ROC curves for all four models

plot(1 - logistic_test_roc$specificities,
logistic_test_roc$sensitivities,
type = "l",
col = "purple",
lwd = 2,
main = "ROC Curve Comparison",
xlab = "1 - Specificity",
ylab = "Sensitivity",
xlim = c(0, 1),
ylim = c(0, 1))

# LDA

lines(1 - lda_test_roc$specificities,
lda_test_roc$sensitivities,
col = "darkblue",
lwd = 2)

# Decision tree

lines(1 - tree_test_roc$specificities,
tree_test_roc$sensitivities,
col = "darkred",
lwd = 2)

# Deep neural network

lines(1 - dnn_test_roc$specificities,
dnn_test_roc$sensitivities,
col = "darkgreen",
lwd = 2)

# Reference line

abline(a = 0, b = 1, col = "grey", lty = 2)

# Add legend

legend("bottomright",
legend = c(
paste("Logistic Regression:", round(logistic_test_auc, 4)),
paste("LDA:", round(lda_test_auc, 4)),
paste("Decision Tree:", round(tree_test_auc, 4)),
paste("Deep Neural Network:", round(dnn_test_auc, 4))),
col = c("purple", "darkblue", "darkred", "darkgreen"),
lwd = 2,
cex = 0.8)

# Section 11: REPRODUCIBILITY

# Check R version

R.version.string

# Check package versions

packageVersion("MASS")
packageVersion("pROC")
packageVersion("rpart")
packageVersion("rpart.plot")
packageVersion("keras3")
packageVersion("tensorflow")

# Display session information

sessionInfo()

# Save session information

capture.output(sessionInfo(),
file = "session_info.txt")