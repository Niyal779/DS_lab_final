data <- read.csv("C:/Users/niyal rahaman/Downloads/Students_Performance_data_set.csv", check.names = FALSE)
head(data)
dim(data)
str(data)



students <- data[, c(2, 7, 15, 27, 29)]

colnames(students) <- c("Gender", "Scholarship",
                        "EnglishProficiency", "SGPA", "CGPA")

print(colSums(is.na(students)))
students <- na.omit(students)

students$Gender <- as.factor(students$Gender)
students$Scholarship <- as.factor(students$Scholarship)
students$EnglishProficiency <- as.factor(students$EnglishProficiency)
head(students)
summary(students)



pearson_result <- cor(students$SGPA, students$CGPA, method = "pearson")
print(pearson_result)
pearson_test <- cor.test(students$SGPA, students$CGPA, method = "pearson")
print(pearson_test)



anova_result <- aov(CGPA ~ EnglishProficiency, data = students)
print(summary(anova_result))

print(aggregate(CGPA ~ EnglishProficiency, data = students, FUN = mean))

anova_p <- summary(anova_result)[[1]][["Pr(>F)"]][1]

if (anova_p < 0.05) {
  print("Reject H0: At least one group mean differs")
} else {
  print("Fail to reject H0")
}



chi_table <- table(students$Gender, students$Scholarship)
print(chi_table)

chi_result <- chisq.test(chi_table)
print(chi_result)

if (chi_result$p.value < 0.05) {
  print("Reject H0: Gender and Scholarship are associated")
} else {
  print("Fail to reject H0")
}




joint_prob <- prop.table(table(students$Gender, students$Scholarship))

gender_prob <- rowSums(joint_prob)
scholarship_prob <- colSums(joint_prob)

mi_result <- sum(joint_prob * log2(joint_prob /
                                     outer(gender_prob, scholarship_prob)))

print(mi_result)
