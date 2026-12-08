# ================================================
# UNIVERSITY OF DOUALA 
# MASTER MIAGE - 2026/2027
#
# TPE DE STATISTIQUE 
#
# Language: R
# Source: UCI Machine Learning Repository 
# ================================================

# MODULE 00 - PROJECT INITIALIZATION 

# Define the working directory
setwd("/home/christ-lowe/Documents/TPE_STATISTIQUE")  

# Display the current working directory 
getwd()  

#  Verify dataset availability 
file.exists("data/raw/student-por.csv")

rm(list = ls())   ### erase all the objects in the memory

# MODULE 01 - DATA IMPORTATION 

## Import the dataset

students <- read.csv("data/raw/student-por.csv", 
                     header = TRUE, ## Indicate whether the row contain the column name
                     sep = ";", ## Defines the column seperator
                     stringsAsFactors = FALSE)  ## Controls the conversion of the text into factors 

## Display the dataset dimensions 

dim(students)

## Number of observations 
nrow(students)

## Number of variables 
ncol(students)

## Validate assignment requirements 
minimum_row <- 300
minimum_column <- 22
row_valid <- nrow(students) >= minimum_row
column_valid <- ncol(students) >= minimum_column
requirement_met <- row_valid & column_valid
print(row_valid)
print(column_valid)
print(requirement_met)

## Display the object class 
class(students)

## Display the first six observations 
head(students)

## Display the last six observations 
tail(students)

## Display the variables names
names(students)


# MODULE 02 - DATA UNDERSTANDING 

## explore the dataset structure 

str(students)

## variables names 
names(students)

## A. Qualitative norminal variables 
#### represent the categorical variables with no natural order

class(students$school)
class(students$sex)
class(students$Mjob)

## B. Qualitative ordinal variables 
#### represent the categorical variables with natural order

class(students$Medu)
class(students$studytime)
class(students$health)

## C. Quantitative discrete variables 
#### Denombrability numerical values 
class(students$age)
class(students$absences)
class(students$G3)

## Identify the class of each variables 
sapply(students, class)

## Generate an initial statistical summary

summary(students)


# MODULE 03 - OBJECT CREATION AND MANIPULATION 

## Creat basic objects 
project_name <- "student Performance Analytics"
academic_year <- "2026-2027"
number_of_students <- nrow(students)
number_of_variables <- ncol(students)
passing_grade <- 10
## Display objects 
print(project_name)
print(academic_year)
print(number_of_students)
print(number_of_variables)
print(passing_grade)

## Extract vectors from the original dataset

ages <- students$age
gender <- students$sex
absences <- students$absences

first_period_grades <- students$G1
second_period_grades <- students$G2
final_grades <- students$G3

study_time <- students$studytime
school <- students$school

## Display vector lengths

length(ages)
length(gender)
length(absences)
length(first_period_grades)
length(second_period_grades)
length(final_grades)
length(study_time)
length(school)

## Access specific observations

final_grades[1]

final_grades[1:5]

final_grades[c(1, 3, 5)]

final_grades[length(final_grades)]

## Calculate average grades

average_grades <- (
  first_period_grades +
    second_period_grades +
    final_grades) / 3

## Calculate grade progression

grade_progression <- final_grades - first_period_grades

## Display the results

head(average_grades)
head(grade_progression)



# MODULE 04 - DATA TYPES AND STRUCTURES

## Identify object classes

class(project_name)
class(number_of_students)
class(passing_grade)

class(ages)
class(gender)
class(absences)
class(final_grades)

class(students)

## Verify data types

is.numeric(ages)
is.numeric(final_grades)
is.integer(absences)
is.character(gender)
is.data.frame(students)

## Convert nominal variables into factors

gender_factor <- factor(gender)
school_factor <- factor(school)
class(gender_factor)
levels(gender_factor)
levels(school_factor)

## Convert study time into an ordered factor

study_time_factor <- factor(
  study_time,
  levels = 1:4,
  labels = c(
    "Less than 2 hours",
    "2 to 5 hours",
    "5 to 10 hours",
    "More than 10 hours"),
  ordered = TRUE)   ### indicate the category naturaly ordered 

class(study_time_factor)
levels(study_time_factor)
head(study_time_factor)

## Create a grade matrix

grade_matrix <- cbind(      ### column bind transforming vectors to columns
  G1 = first_period_grades,
  G2 = second_period_grades,
  G3 = final_grades)

class(grade_matrix)
dim(grade_matrix)
head(grade_matrix)

## Access matrix elements

grade_matrix[1, 1]
grade_matrix[1, ]
grade_matrix[, 3]
grade_matrix[1:5, ]

## Create a project information list

project_information <- list(
  Name = project_name,
  AcademicYear = academic_year,
  Observations = number_of_students,
  Variables = number_of_variables,
  Dataset = students)

class(project_information)
names(project_information)
project_information$Name
project_information$Observations

## Identify all original variable classes

variable_classes <- sapply(students, class)
print(variable_classes)

## Count variables by R class

table(variable_classes)



# MODULE 05 - DATA QUALITY ASSESSMENT

## Count missing values

total_missing_values <- sum(is.na(students))
print(total_missing_values)

## Count missing values by variable

missing_by_variable <- colSums(is.na(students))
print(missing_by_variable)

## Calculate the missing value percentage

missing_percentage <- (
  total_missing_values /
    (nrow(students) * ncol(students))) * 100

print(missing_percentage)

## Identify character variables

character_columns <- sapply(students, is.character)

## Count blank character values

blank_values <- sapply(
  students[, character_columns, drop = FALSE],
  function(x) sum(trimws(x) == "", na.rm = TRUE))   ## trimws() delete space in the beginning and the end of a character

print(blank_values)

total_blank_values <- sum(blank_values)

print(total_blank_values)

## Detect exact duplicate rows

duplicate_rows <- duplicated(students)
number_of_duplicates <- sum(duplicate_rows)

print(number_of_duplicates)

## Display duplicate rows, if any

students[duplicate_rows, ]

## Validate academic grades

invalid_G1 <- sum(
  first_period_grades < 0 |
    first_period_grades > 20,
  na.rm = TRUE)

invalid_G2 <- sum(
  second_period_grades < 0 |
    second_period_grades > 20,
  na.rm = TRUE)

invalid_G3 <- sum(
  final_grades < 0 |
    final_grades > 20,
  na.rm = TRUE)

print(invalid_G1)
print(invalid_G2)
print(invalid_G3)

## Validate student ages

invalid_ages <- sum(
  ages < 15 | ages > 22,
  na.rm = TRUE)

print(invalid_ages)

# Verify that absences are non-negative

invalid_absences <- sum(
  absences < 0,
  na.rm = TRUE)

print(invalid_absences)

## Validate categorical values

unique(gender)
unique(school)
unique(study_time)

invalid_gender <- sum(
  !gender %in% c("M", "F"),  ## %in% verify that a value belong to a set of values
  na.rm = TRUE)

invalid_study_time <- sum(
  !study_time %in% 1:4,
  na.rm = TRUE)

print(invalid_gender)
print(invalid_study_time)

## Create the data quality report

quality_report <- data.frame(
  
  Criterion = c(
    "Missing values",
    "Blank character values",
    "Exact duplicate rows",
    "Invalid first-period grades",
    "Invalid second-period grades",
    "Invalid final grades",
    "Invalid ages",
    "Negative absences",
    "Invalid gender categories",
    "Invalid study time categories"),
  Count = c(
    total_missing_values,
    total_blank_values,
    number_of_duplicates,
    invalid_G1,
    invalid_G2,
    invalid_G3,
    invalid_ages,
    invalid_absences,
    invalid_gender,
    invalid_study_time))

quality_report$Status <- ifelse(
  quality_report$Count == 0,
  "Passed",
  "Review required")

print(quality_report)

## Create a working copy of the original dataset

students_clean <- students

## Verify the working dataset

dim(students_clean)

## Ensure that the output directory exists

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE)

## Export data quality results

write.csv(
  quality_report,
  "data/processed/data_quality_report.csv",
  row.names = FALSE)




# MODULE 06 - DESCRIPTIVE STATISTICS

## Calculate the number of observations

length(ages)
length(absences)
length(final_grades)

sum(!is.na(final_grades))

## Calculate total values

total_absences <- sum(absences, na.rm = TRUE)

total_final_grades <- sum(
  final_grades,
  na.rm = TRUE)

print(total_absences)
print(total_final_grades)

## Calculate arithmetic means

mean_age <- mean(ages, na.rm = TRUE)
mean_absences <- mean(absences, na.rm = TRUE)
mean_G1 <- mean(first_period_grades, na.rm = TRUE)
mean_G2 <- mean(second_period_grades, na.rm = TRUE)
mean_G3 <- mean(final_grades, na.rm = TRUE)

print(mean_age)
print(mean_absences)

print(mean_G1)
print(mean_G2)
print(mean_G3)

## Verify the arithmetic mean formula

manual_mean <- sum(final_grades, na.rm = TRUE) /
  sum(!is.na(final_grades))

print(manual_mean)
print(mean_G3)

all.equal(manual_mean, mean_G3)  ## all.equal compare two numerical results taking in account rounding


## Calculate minimum values

min(ages, na.rm = TRUE)
min(absences, na.rm = TRUE)
min(final_grades, na.rm = TRUE)

## Calculate maximum values

max(ages, na.rm = TRUE)
max(absences, na.rm = TRUE)
max(final_grades, na.rm = TRUE)

## Calculate medians

median_age <- median(ages, na.rm = TRUE)
median_absences <- median(absences, na.rm = TRUE)
median_G3 <- median(final_grades, na.rm = TRUE)

print(median_age)
print(median_absences)
print(median_G3)

## Determine the statistical mode

grade_frequencies <- table(final_grades)

modal_grades <- names(grade_frequencies)[
  grade_frequencies == max(grade_frequencies)]

print(modal_grades)

## Create a descriptive statistics table

descriptive_statistics <- data.frame(
  
  Variable = c(
    "Age",
    "Absences",
    "First-period grade",
    "Second-period grade",
    "Final grade"),
  Count = c(
    sum(!is.na(ages)),
    sum(!is.na(absences)),
    sum(!is.na(first_period_grades)),
    sum(!is.na(second_period_grades)),
    sum(!is.na(final_grades))),
  Mean = c(
    mean(ages, na.rm = TRUE),
    mean(absences, na.rm = TRUE),
    mean(first_period_grades, na.rm = TRUE),
    mean(second_period_grades, na.rm = TRUE),
    mean(final_grades, na.rm = TRUE)),
  Median = c(
    median(ages, na.rm = TRUE),
    median(absences, na.rm = TRUE),
    median(first_period_grades, na.rm = TRUE),
    median(second_period_grades, na.rm = TRUE),
    median(final_grades, na.rm = TRUE)),
  Minimum = c(
    min(ages, na.rm = TRUE),
    min(absences, na.rm = TRUE),
    min(first_period_grades, na.rm = TRUE),
    min(second_period_grades, na.rm = TRUE),
    min(final_grades, na.rm = TRUE)),
  Maximum = c(
    max(ages, na.rm = TRUE),
    max(absences, na.rm = TRUE),
    max(first_period_grades, na.rm = TRUE),
    max(second_period_grades, na.rm = TRUE),
    max(final_grades, na.rm = TRUE)))

## Round the mean values

descriptive_statistics$Mean <- round(
  descriptive_statistics$Mean,2)

print(descriptive_statistics)

## Export descriptive statistics

write.csv(
  descriptive_statistics,
  "data/processed/descriptive_statistics.csv",
  row.names = FALSE)



# MODULE 07 - MEASURES OF DISPERSION

## Calculate the range of observed values

range(ages, na.rm = TRUE)
range(absences, na.rm = TRUE)
range(final_grades, na.rm = TRUE)

## Calculate the statistical range

age_range <- diff(range(ages, na.rm = TRUE))
absence_range <- diff(range(absences, na.rm = TRUE))
grade_range <- diff(range(final_grades, na.rm = TRUE))

print(age_range)
print(absence_range)
print(grade_range)

## Calculate sample variances

age_variance <- var(ages, na.rm = TRUE)

absence_variance <- var(absences, na.rm = TRUE)

G1_variance <- var(
  first_period_grades,
  na.rm = TRUE)

G2_variance <- var(
  second_period_grades,
  na.rm = TRUE)

G3_variance <- var(
  final_grades,
  na.rm = TRUE)

print(age_variance)
print(absence_variance)
print(G1_variance)
print(G2_variance)
print(G3_variance)

## Calculate standard deviations

age_sd <- sd(ages, na.rm = TRUE)

absence_sd <- sd(absences, na.rm = TRUE)

G1_sd <- sd(first_period_grades, na.rm = TRUE)
G2_sd <- sd(second_period_grades, na.rm = TRUE)
G3_sd <- sd(final_grades, na.rm = TRUE)

print(age_sd)
print(absence_sd)

print(G1_sd)
print(G2_sd)
print(G3_sd)

## Calculate quartiles

quantile(ages, na.rm = TRUE)
quantile(absences, na.rm = TRUE)
quantile(final_grades, na.rm = TRUE)

## Calculate the interquartile range

IQR(ages, na.rm = TRUE)
IQR(absences, na.rm = TRUE)
IQR(final_grades, na.rm = TRUE)

# MODULE 08 - COVARIANCE AND CORRELATION

## Calculate covariance between variables

cov(ages, final_grades, use = "complete.obs")
cov(absences, final_grades, use = "complete.obs")
cov(first_period_grades, final_grades,use = "complete.obs")
cov(second_period_grades, final_grades,use = "complete.obs")

## Select numerical variables

numerical_data <- students[, c(
  "age",
  "absences",
  "G1",
  "G2",
  "G3"
)]

## Calculate the covariance matrix

covariance_matrix <- cov(
  numerical_data,
  use = "complete.obs")

print(round(covariance_matrix, 3))

## Calculate Pearson correlations

cor(
  ages,
  final_grades,
  use = "complete.obs",
  method = "pearson")

cor(
  absences,
  final_grades,
  use = "complete.obs",
  method = "pearson")

cor(
  first_period_grades,
  final_grades,
  use = "complete.obs",
  method = "pearson")

cor(
  second_period_grades,
  final_grades,
  use = "complete.obs",
  method = "pearson")

## Calculate the Pearson correlation matrix

correlation_matrix <- cor(
  numerical_data,
  use = "complete.obs",
  method = "pearson")

print(round(correlation_matrix, 3))

## Export statistical matrices

write.csv(
  covariance_matrix,
  "data/processed/covariance_matrix.csv")

write.csv(
  correlation_matrix,
  "data/processed/correlation_matrix.csv")



# MODULE 09 - VECTOR GENERATION AND RANDOM SAMPLING

## Generate student identifiers

student_ids <- seq(     ## generate sequence of values 
  from = 1,
  to = nrow(students),
  by = 1)

head(student_ids)
tail(student_ids)
length(student_ids)

## Generate sequences

seq(1, 20, by = 2)
seq(0, 20, by = 5)
seq(0, 1, length.out = 5)

## Repeat values

rep("Student", times = 5)
rep(c("A", "B"), times = 4)
rep(c("A", "B"), each = 4)

## Create a descriptive label vector

observation_labels <- rep(
  "Student observation",
  times = nrow(students))

head(observation_labels)
length(observation_labels)

## Set the random seed

set.seed(2026)

## Select 100 student row indices

sample_indices <- sample(    ### permit a random selection
  student_ids,
  size = 100,
  replace = FALSE)

print(sample_indices)
length(sample_indices)


# Extract the selected student observations

student_sample <- students[
  sample_indices,
  ,
  drop = FALSE]

dim(student_sample)
head(student_sample)




# MODULE 10 - LOGICAL OPERATIONS
## Identify successful students

passed <- final_grades >= passing_grade

## Identify unsuccessful students

failed <- final_grades < passing_grade

class(passed)
head(passed)
head(failed)

## Count successful and unsuccessful students

number_passed <- sum(passed, na.rm = TRUE)
number_failed <- sum(failed, na.rm = TRUE)

print(number_passed)
print(number_failed)

## Calculate academic success indicators

valid_grade_count <- sum(!is.na(final_grades))

success_rate <- (number_passed / valid_grade_count) * 100

failure_rate <- (number_failed / valid_grade_count) * 100

print(round(success_rate, 2))
print(round(failure_rate, 2))

## Verify total percentage

round(success_rate + failure_rate, 2)

mean(passed, na.rm = TRUE) * 100

## Students aged at least 18 who passed

adult_success <- ages >= 18 & passed

sum(adult_success, na.rm = TRUE)

## Students with high grades or no absences

high_grade_or_no_absence <- (
  final_grades >= 16 |
    absences == 0)

sum(high_grade_or_no_absence, na.rm = TRUE)

## Students who did not pass

sum(!passed, na.rm = TRUE)

## Create academic status

academic_status <- ifelse(
  passed,
  "Passed",
  "Failed")

head(academic_status)

table(academic_status, useNA = "ifany")



# MODULE 11 - DATAFRAME MANIPULATION

## Create an analytical DataFrame

academic_results <- data.frame(
  
  StudentID = student_ids,
  
  Age = ages,
  
  Gender = gender_factor,
  
  School = school_factor,
  
  Absences = absences,
  
  StudyTime = study_time_factor,
  
  G1 = first_period_grades,
  
  G2 = second_period_grades,
  
  G3 = final_grades,
  
  AverageGrade = average_grades,
  
  GradeProgression = grade_progression,
  
  Passed = passed,
  
  AcademicStatus = academic_status)

head(academic_results)
dim(academic_results)
str(academic_results)


## Access specific elements

academic_results[1, 1]

## Access the first row

academic_results[1, ]

## Access the first five rows

academic_results[1:5, ]

## Access the final grade column

academic_results$G3

## Select specific columns

academic_results[, c(
  "StudentID",
  "G1",
  "G2",
  "G3")]

## Identify students with zero absences

academic_results$NoAbsence <- (academic_results$Absences == 0)

## Calculate the average grade rounded to two decimals

academic_results$AverageGradeRounded <- round(
  academic_results$AverageGrade,2)

head(academic_results)

## Create a temporary demonstration copy

demonstration_data <- head(academic_results, 5)

## Add a demonstration column

demonstration_data$ReviewStatus <- "Not reviewed"

## Modify a specific cell

demonstration_data[1, "ReviewStatus"] <- "Reviewed"

print(demonstration_data)

## Extract successful students

successful_students <- subset(
  academic_results,
  Passed == TRUE)

## Extract unsuccessful students

unsuccessful_students <- subset(
  academic_results,
  Passed == FALSE)

## Extract students with grades of at least 16

high_performing_students <- subset(
  academic_results,
  G3 >= 16)

nrow(successful_students)
nrow(unsuccessful_students)
nrow(high_performing_students)

## Rank students by final grade

student_ranking <- academic_results[
  order(
    academic_results$G3,
    decreasing = TRUE),]

## Display the first ten ranked observations

head(student_ranking[, c(
    "StudentID",
    "G3",
    "AverageGrade",
    "Absences")], 10)

## Demonstrate the attach function

attach(
  academic_results,
  name = "academic_demo")

head(G3)

head(AverageGrade)

## Detach the DataFrame after use

detach("academic_demo")

academic_results$G3

## Calculate average final grades by school

school_performance <- aggregate(
  G3 ~ School,
  data = academic_results,
  FUN = mean)

print(school_performance)

## Calculate average final grades by study time

study_performance <- aggregate(
  G3 ~ StudyTime,
  data = academic_results,
  FUN = mean)

print(study_performance)

## Calculate average final grades by gender

gender_performance <- aggregate(
  G3 ~ Gender,
  data = academic_results,
  FUN = mean)

print(gender_performance)

## Export the analytical dataset

write.csv(
  academic_results,
  "data/processed/academic_results.csv",
  row.names = FALSE)

## Export ranked observations

write.csv(
  student_ranking,
  "data/processed/student_ranking.csv",
  row.names = FALSE)




# MODULE 12 - STATISTICAL SUMMARY

## Generate individual statistical summaries

summary(ages)
summary(absences)
summary(first_period_grades)
summary(second_period_grades)
summary(final_grades)

## Generate categorical summaries

summary(gender_factor)
summary(school_factor)
summary(study_time_factor)

## Summarize the original dataset

summary(students)

## Summarize the analytical dataset

summary(academic_results)


## Create the report directory if necessary

dir.create("rapport",showWarnings = FALSE)

## Export the original dataset summary

capture.output(summary(students),
  file = "rapport/original_dataset_summary.txt")

## Export the analytical dataset summary

capture.output(summary(academic_results),
  file = "rapport/academic_dataset_summary.txt")




# MODULE 13 - FREQUENCY DISTRIBUTION
## Calculate absolute frequencies

gender_frequency <- table(gender_factor)
school_frequency <- table(school_factor)
age_frequency <- table(ages)
grade_frequency <- table(final_grades)
status_frequency <- table(academic_status)

print(gender_frequency)
print(school_frequency)
print(age_frequency)
print(grade_frequency)
print(status_frequency)


## Calculate relative frequencies

gender_relative <- prop.table(gender_frequency)
school_relative <- prop.table(school_frequency)
grade_relative <- prop.table(grade_frequency)
status_relative <- prop.table(status_frequency)

print(gender_relative)
print(school_relative)
print(grade_relative)
print(status_relative)

sum(grade_relative)

## Create an ordered frequency table for grades

grade_frequency <- table(factor(final_grades, levels = 0:20))

## Calculate cumulative absolute frequencies

cumulative_grade_frequency <- cumsum(grade_frequency)

print(grade_frequency)
print(cumulative_grade_frequency)

tail(cumulative_grade_frequency, 1)

sum(!is.na(final_grades))

## Calculate cumulative relative frequencies

cumulative_grade_relative <- cumsum(
  prop.table(grade_frequency))

print(cumulative_grade_relative)

## Calculate cumulative percentages

cumulative_grade_percentage <- (cumulative_grade_relative * 100)

print(round(cumulative_grade_percentage, 2))


## Create the final grade frequency distribution

frequency_distribution <- data.frame(
  
  Grade = as.integer(names(grade_frequency)),
  
  Frequency = as.integer(grade_frequency),
  
  RelativeFrequency = as.numeric(
    prop.table(grade_frequency)),
   Percentage = as.numeric(
    prop.table(grade_frequency) * 100),
  CumulativeFrequency = as.numeric(
    cumsum(grade_frequency)),
  CumulativePercentage = as.numeric(
    cumsum(prop.table(grade_frequency)) * 100))

## Round selected columns

frequency_distribution$RelativeFrequency <- round(
  frequency_distribution$RelativeFrequency,4)

frequency_distribution$Percentage <- round(
  frequency_distribution$Percentage,2)

frequency_distribution$CumulativePercentage <- round(
  frequency_distribution$CumulativePercentage,2)

print(frequency_distribution)


## Export the frequency distribution

write.csv(
  frequency_distribution,
  "data/processed/grade_frequency_distribution.csv",
  row.names = FALSE)


## Create a contingency table

school_status_table <- table(
  School = school_factor,
  Status = academic_status)

print(school_status_table)

## Add row and column totals

addmargins(school_status_table)





# MODULE 14 - DATA VISUALIZATION
## Define visualization colors

primary_color <- "#2563EB"

secondary_color <- "#0F766E"

success_color <- "#16A34A"

failure_color <- "#DC2626"

neutral_color <- "#64748B"

## Create the output directory

dir.create("figures",showWarnings = FALSE)


## Histogram of final grades

hist(
  
  final_grades,
  
  breaks = seq(0, 20, by = 2),
  
  col = primary_color,
  
  border = "white",
  
  main = "Distribution of Final Grades",
  
  xlab = "Final Grade (out of 20)",
  
  ylab = "Frequency",
  
  freq = TRUE
  
)

## Add the mean

abline(
  v = mean_G3,
  col = failure_color,
  lwd = 2,
  lty = 2
)

## Add the median

abline(
  v = median_G3,
  col = secondary_color,
  lwd = 2,
  lty = 3
)

## Add a legend

legend(
  
  "topleft",
  
  legend = c("Mean", "Median"),
  
  col = c(
    failure_color,
    secondary_color
  ),
  
  lty = c(2, 3),
  
  lwd = 2,
  
  bty = "n"
  
)

## Store histogram properties

H <- hist(
  final_grades,
  breaks = seq(0, 20, by = 2),
  plot = FALSE
)

## Display class boundaries

H$breaks

## Display class frequencies

H$counts

## Display class midpoints

H$mids

## Display class densities

H$density

## Create the histogram class table

histogram_table <- data.frame(
  
  LowerBoundary = head(H$breaks, -1),
  
  UpperBoundary = tail(H$breaks, -1),
  
  Midpoint = H$mids,
  
  Frequency = H$counts,
  
  CumulativeFrequency = cumsum(H$counts)
  
)

print(histogram_table)

sum(H$counts)

## Export histogram information

write.csv(
  histogram_table,
  "data/processed/histogram_distribution.csv",
  row.names = FALSE
)

## Histogram of school absences

hist(
  
  absences,
  
  breaks = 10,
  
  col = secondary_color,
  
  border = "white",
  
  main = "Distribution of School Absences",
  
  xlab = "Number of Absences",
  
  ylab = "Frequency",
  
  freq = TRUE
  
)

## Boxplot of final grades

boxplot(
  
  final_grades,
  
  horizontal = TRUE,
  
  col = primary_color,
  
  main = "Boxplot of Final Grades",
  
  xlab = "Final Grade (out of 20)",
  
  border = "#1E293B"
  
)

## Extract boxplot statistics

grade_boxplot <- boxplot.stats(final_grades)

grade_boxplot$stats

grade_boxplot$out

length(grade_boxplot$out)

## Compare academic grade distributions

boxplot(
  
  first_period_grades,
  
  second_period_grades,
  
  final_grades,
  
  names = c("G1", "G2", "G3"),
  
  col = c(
    "#93C5FD",
    "#60A5FA",
    primary_color
  ),
  
  main = "Academic Grade Comparison",
  
  xlab = "Academic Period",
  
  ylab = "Grade (out of 20)",
  
  ylim = c(0, 20)
  
)

## Compare grades across study time categories

boxplot(
  
  G3 ~ StudyTime,
  
  data = academic_results,
  
  col = "#93C5FD",
  
  names = c(
    "< 2 h",
    "2-5 h",
    "5-10 h",
    "> 10 h"
  ),
  
  main = "Final Grades by Weekly Study Time",
  
  xlab = "Weekly Study Time",
  
  ylab = "Final Grade (out of 20)",
  
  ylim = c(0, 20)
  
)


## Bar chart of final grade frequencies

barplot(
  
  grade_frequency,
  
  col = primary_color,
  
  border = NA,
  
  main = "Final Grade Frequency Distribution",
  
  xlab = "Final Grade",
  
  ylab = "Number of Students",
  
  las = 1
)


## Prepare academic status frequencies

success_distribution <- table(
  factor(
    academic_status,
    levels = c("Passed", "Failed")
  )
)

## Calculate percentages

success_percentages <- round(
  prop.table(success_distribution) * 100,
  1
)

## Create labels

success_labels <- paste0(       ### combine multiple character
  
  names(success_distribution),
  
  "\n",
  
  success_percentages,
  
  "%"
  
)

## Create the pie chart

pie(
  
  success_distribution,
  
  labels = success_labels,
  
  col = c(
    success_color,
    failure_color
  ),
  
  main = "Academic Success Distribution",
  
  clockwise = TRUE
  
)

## Pie chart of school distribution

school_percentages <- round(
  prop.table(school_frequency) * 100,
  1
)

school_labels <- paste0(
  names(school_frequency),
  "\n",
  school_percentages,
  "%"
)

pie(
  
  school_frequency,
  
  labels = school_labels,
  
  col = c(
    primary_color,
    secondary_color
  ),
  
  main = "Student Distribution by School"
  
)

## Export a histogram as a high-resolution image

png(
  
  filename = "figures/final_grade_histogram.png",
  
  width = 1800,
  
  height = 1200,
  
  res = 200
  
)

hist(
  
  final_grades,
  
  breaks = seq(0, 20, by = 2),
  
  col = primary_color,
  
  border = "white",
  
  main = "Distribution of Final Grades",
  
  xlab = "Final Grade (out of 20)",
  
  ylab = "Frequency",
  
  freq = TRUE
  
)

abline(
  v = mean_G3,
  col = failure_color,
  lwd = 2,
  lty = 2
)

abline(
  v = median_G3,
  col = secondary_color,
  lwd = 2,
  lty = 3
)

legend(
  "topleft",
  legend = c("Mean", "Median"),
  col = c(failure_color, secondary_color),
  lty = c(2, 3),
  lwd = 2,
  bty = "n"
)

# Close the graphic device

dev.off()




# MODULE 15 - STATISTICAL DASHBOARD
## Save the current graphical settings

old_parameters <- par(no.readonly = TRUE)

## Define a 2 x 2 graphical layout

par(
  mfrow = c(2, 2),
  mar = c(4, 4, 3, 1),
  oma = c(0, 0, 3, 0)
)

## CHART 1 - Final grade distribution

hist(
  
  final_grades,
  
  breaks = seq(0, 20, by = 2),
  
  col = primary_color,
  
  border = "white",
  
  main = "Final Grade Distribution",
  
  xlab = "Final Grade",
  
  ylab = "Frequency",
  
  freq = TRUE
  
)

abline(
  v = mean_G3,
  col = failure_color,
  lty = 2,
  lwd = 2
)

## CHART 2 - Academic grade comparison

boxplot(
  
  first_period_grades,
  
  second_period_grades,
  
  final_grades,
  
  names = c("G1", "G2", "G3"),
  
  col = c(
    "#93C5FD",
    "#60A5FA",
    primary_color
  ),
  
  main = "Academic Grade Comparison",
  
  ylab = "Grade",
  
  ylim = c(0, 20)
  
)

## CHART 3 - Academic success distribution

pie(
  
  success_distribution,
  
  labels = success_labels,
  
  col = c(
    success_color,
    failure_color
  ),
  
  main = "Academic Success"
  
)





# MODULE 16 - RESULTS AND INTERPRETATION

## Create key statistical indicators

key_indicators <- data.frame(
  
  Indicator = c(
    
    "Total observations",
    
    "Original variables",
    
    "Average student age",
    
    "Average school absences",
    
    "Mean first-period grade",
    
    "Mean second-period grade",
    
    "Mean final grade",
    
    "Median final grade",
    
    "Final grade standard deviation",
    
    "Minimum final grade",
    
    "Maximum final grade",
    
    "Successful students",
    
    "Unsuccessful students",
    
    "Success rate (%)",
    
    "Failure rate (%)",
    
    "Average grade progression"
    
  ),
  
  Value = c(
    
    nrow(students),
    
    ncol(students),
    
    mean_age,
    
    mean_absences,
    
    mean_G1,
    
    mean_G2,
    
    mean_G3,
    
    median_G3,
    
    G3_sd,
    
    min(final_grades, na.rm = TRUE),
    
    max(final_grades, na.rm = TRUE),
    
    number_passed,
    
    number_failed,
    
    success_rate,
    
    failure_rate,
    
    mean(grade_progression, na.rm = TRUE)
    
  )
  
)

## Round statistical values

key_indicators$Value <- round(
  key_indicators$Value,
  2
)

print(key_indicators)



