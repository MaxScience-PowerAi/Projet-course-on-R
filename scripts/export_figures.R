# Reproduce figure exports from the project root, using Base R.
# This companion script does not modify TPE_Statistique.R.
students <- read.csv("data/raw/student-por.csv", sep = ";", header = TRUE, stringsAsFactors = FALSE)
stopifnot(nrow(students) == 649, ncol(students) == 33)
ages <- students$age
absences <- students$absences
first_period_grades <- students$G1
second_period_grades <- students$G2
final_grades <- students$G3
mean_G3 <- mean(final_grades, na.rm = TRUE)
median_G3 <- median(final_grades, na.rm = TRUE)
academic_status <- ifelse(final_grades >= 10, "Passed", "Failed")
academic_results <- data.frame(G3 = final_grades, StudyTime = factor(students$studytime, levels = 1:4, ordered = TRUE))
grade_frequency <- table(factor(final_grades, levels = 0:20))
school_frequency <- table(students$school)
## Define visualization colors

primary_color <- "#2563EB"

secondary_color <- "#0F766E"

success_color <- "#16A34A"

failure_color <- "#DC2626"

neutral_color <- "#64748B"

## Create the output directory

dir.create("figures",showWarnings = FALSE)


png("figures/absences_histogram.png", width = 1800, height = 1200, res = 200)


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


dev.off()

png("figures/final_grade_boxplot.png", width = 1800, height = 1200, res = 200)


boxplot(
  
  final_grades,
  
  horizontal = TRUE,
  
  col = primary_color,
  
  main = "Boxplot of Final Grades",
  
  xlab = "Final Grade (out of 20)",
  
  border = "#1E293B"
  
)


dev.off()

png("figures/academic_grade_comparison.png", width = 1800, height = 1200, res = 200)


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


dev.off()

png("figures/study_time_boxplot.png", width = 1800, height = 1200, res = 200)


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



dev.off()

png("figures/grade_frequency_barplot.png", width = 1800, height = 1200, res = 200)


barplot(
  
  grade_frequency,
  
  col = primary_color,
  
  border = NA,
  
  main = "Final Grade Frequency Distribution",
  
  xlab = "Final Grade",
  
  ylab = "Number of Students",
  
  las = 1
)



dev.off()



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


png("figures/academic_success_pie.png", width = 1800, height = 1200, res = 200)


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


dev.off()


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


png("figures/school_distribution_pie.png", width = 1800, height = 1200, res = 200)

pie(
  
  school_frequency,
  
  labels = school_labels,
  
  col = c(
    primary_color,
    secondary_color
  ),
  
  main = "Student Distribution by School"
  
)


dev.off()

png("figures/academic_dashboard.png", width = 2400, height = 1800, res = 200)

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






par(old_parameters)

dev.off()
