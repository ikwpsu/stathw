# Homework 1
# Ian Wardle

# Problem 1
# Setup

student_id <- c("S01", "S02", "S03", "S04", "S05", "S06")
section <- c("A", "B", "A", "B", "A", "B")
quiz1 <- c(82, 91, 76, 88, 95, 69)
quiz2 <- c(85, 89, 80, 92, 94, 74)
passed <- c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)

# Part A
# convert section to a factor with levels in the order A, B
section <- factor(section, levels = c("A", "B"))

#create a data frame with all five vectors
students <- data.frame(
  student_id,
  section,
  quiz1,
  quiz2,
  passed
)

students

#create a matrix with student IDs as row names
score_matrix <- matrix(
  c(quiz1, quiz2),
  nrow = length(student_id),
  ncol = 2,
  dimnames = list(student_id, c("quiz1", "quiz2"))
)

score_matrix

#create a list containing the course, scores, and cutoffs
cutoffs <- c(pass = 70, excellent = 90)

course_record <- list(
  course = "R Programming",
  scores = students,
  cutoffs = cutoffs
)

course_record

#inspect the objects
class(section)
length(section)
str(section)

class(score_matrix)
dim(score_matrix)
str(score_matrix)

class(students)
dim(students)
str(students)

class(course_record)
length(course_record)
str(course_record)

# A vector is one line of values, while a matrix has rows and columns.
# A factor is used for categories such as sections A and B.
# A list can hold different kinds of objects, while a data frame is a table.

# Part B
#extract student S04's second quiz score
s04_quiz2 <- score_matrix["S04", "quiz2"]
s04_quiz2

#extract the first two matrix rows and preserve the matrix dimensions
first_two_rows <- score_matrix[1:2, , drop = FALSE]
first_two_rows

#extract course_record once with each method
course_single_bracket <- course_record["course"]
course_double_bracket <- course_record[["course"]]
course_dollar <- course_record$course

course_single_bracket
course_double_bracket
course_dollar

# [ ] returns a smaller list, while [[ ]] and $ return the actual value.

# Part C
#add the row-wise average of the two quizzes to students
students$average <- rowMeans(score_matrix)
students

#add a column showing whether the average is at least 90
students$excellent <- students$average >= 90
students

#select section A students whose average is at least 80
section_a_students <- students[
  students$section == "A" & students$average >= 80,
]

section_a_students

#return only student_id, section, and average for that subset
section_a_summary <- section_a_students[
  , c("student_id", "section", "average")
]

section_a_summary

#create a named numeric vector of all student averages
student_averages <- students$average
names(student_averages) <- students$student_id

student_averages

# These calculations are vectorized because R performs them on all students
# at once using rowMeans(), comparisons, and subsetting, without a loop.

# Problem 2
# Setup

csv_text <- "sample_id,site,temp_c,ph,status
M01,North,18.2,7.1,ok
M02,South,20.5,,ok
M03,North,NA,6.8,review
M04,East,22.1,7.4,ok
M05,South,19.7,7.0,review
M06,East,23.0,NA,ok
M07,North,17.8,6.9,ok
M08,South,21.2,7.2,ok"

# Part A
#import the CSV text and treat blanks and NA as missing
measurements <- read.csv(
  text = csv_text,
  na.strings = c("", "NA")
)

#inspect the imported data
head(measurements)
str(measurements)
dim(measurements)
names(measurements)

#count missing values in each column
colSums(is.na(measurements))

#create a data frame containing only complete observations
measurements_complete <- measurements[complete.cases(measurements), ]
measurements_complete

#report the sample IDs removed by the complete-case filter
removed_ids <- measurements$sample_id[
  !complete.cases(measurements)
]

removed_ids

# NA means that a value is missing, so is.na() should be used to find it.
# Comparing a value with NA using == does not give a useful TRUE or FALSE result.

# Part B
# convert site and status to factors and report their levels
measurements$site <- factor(measurements$site)
measurements$status <- factor(measurements$status)

levels(measurements$site)
levels(measurements$status)

#create temp_f = temp_c * 9 / 5 + 32
measurements$temp_f <- measurements$temp_c * 9 / 5 + 32

#create ph_below_7, preserving missing pH values
measurements$ph_below_7 <- measurements$ph < 7

#select complete observations from North or South whose status is "ok"
selected_measurements <- measurements[
  complete.cases(measurements) &
    measurements$site %in% c("North", "South") &
    measurements$status == "ok",
  c("sample_id", "site", "temp_c", "temp_f", "ph")
]

#return only sample_id, site, temp_c, temp_f, and ph
selected_measurements

#calculate the overall mean Celsius temperature and the South-site mean, ignoring missing values
overall_mean_temp <- mean(measurements$temp_c, na.rm = TRUE)
south_mean_temp <- mean(
  measurements$temp_c[measurements$site == "South"],
  na.rm = TRUE
)

overall_mean_temp
south_mean_temp

# Part C
#run the setup code
A <- matrix(1:4, nrow = 2)
B <- matrix(5:8, nrow = 2)

A
B

#element-wise multiplication
A_times_B <- A * B
A_times_B

dim(A_times_B)

#matrix multiplication
A_matrix_times_B <- A %*% B
A_matrix_times_B

dim(A_matrix_times_B)

# A * B multiplies matching entries in the two matrices.
# A %*% B uses matrix multiplication, which combines rows and columns.
# Both results have dimensions 2 by 2.

# Problem 3
# Setup

student_id <- paste0("P", sprintf("%02d", 1:8))
scores <- c(95, 82, NA, 67, 74, 88, 59, 91)

# Part A
#write a function that returns a letter grade

grade_one <- function(
    score,
    a_min = 90,
    b_min = 80,
    c_min = 70,
    d_min = 60
) {
  if (is.na(score)) {
    return(NA_character_)
  } else if (score >= a_min) {
    return("A")
  } else if (score >= b_min) {
    return("B")
  } else if (score >= c_min) {
    return("C")
  } else if (score >= d_min) {
    return("D")
  } else {
    return("F")
  }
}

grade_one(NA)
grade_one(90)
grade_one(80)
grade_one(85)
grade_one(74)

# Part B
#create a character vector for the grades
grades <- rep(NA_character_, length(scores))

#apply grade_one to each score and save the result
for (i in seq_along(scores)) {
  grades[i] <- grade_one(scores[i])
}

#use student IDs as the grade names
names(grades) <- student_id

grades

# The loop checks one score at a time and stores its letter grade in grades.

# Part C-1
#write a function that summarizes a numeric vector

summarize_scores <- function(x, na.rm = TRUE, digits = 1) {
  c(
    total_count = length(x),
    missing_count = sum(is.na(x)),
    mean = round(mean(x, na.rm = na.rm), digits),
    standard_deviation = round(sd(x, na.rm = na.rm), digits),
    minimum = round(min(x, na.rm = na.rm), digits),
    maximum = round(max(x, na.rm = na.rm), digits)
  )
}

#call the function once with the defaults
summarize_scores(scores)

#call the function with named arguments
summarize_scores(x = scores, na.rm = TRUE, digits = 2)

# Part C-2
#write a function that plots scores against their positions
plot_scores <- function(x, ...) {
  plot(seq_along(x), x, ...)
}

#test the plotting function
plot_scores(
  scores,
  type = "b",
  pch = 19,
  xlab = "Position",
  ylab = "Score",
  main = "Student Scores"
)
