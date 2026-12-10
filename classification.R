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


