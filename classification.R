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
