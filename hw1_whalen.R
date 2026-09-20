# STAT 184 - Homework 1
# Andrew Whalen


# Problem 1

student_id <- c("S01", "S02", "S03", "S04", "S05", "S06")
section <- c("A", "B", "A", "B", "A", "B")
quiz1 <- c(82, 91, 76, 88, 95, 69)
quiz2 <- c(85, 89, 80, 92, 94, 74)
passed <- c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)


# Part A: Building data structures

section <- factor(section, levels = c("A", "B"))

section

students <- data.frame(
  student_id = student_id,
  section = section,
  quiz1 = quiz1,
  quiz2 = quiz2,
  passed = passed,
  stringsAsFactors = FALSE
)

students

score_matrix <- cbind(quiz1, quiz2)

rownames(score_matrix) <- student_id
colnames(score_matrix) <- c("quiz1", "quiz2")

score_matrix

course_record <- list(
  course = "R Programming",
  scores = students,
  cutoffs = c(pass = 70, excellent = 90)
)

course_record

typeof(section); class(section); length(section)

typeof(students); class(students); length(students); dim(students)

typeof(score_matrix); class(score_matrix); length(score_matrix); dim(score_matrix)

typeof(course_record); class(course_record); length(course_record)

str(students)

str(course_record)

# ANSWER:
#
# A vector is a sequence of values of one type in one dimension; a matrix is the same thing with rows and columns, so both coerce everything to a single type.
#
# A list is one dimensional but each element can be a different type and length. This is how course_record holds a string, a data frame, and a numeric vector.
#
# A data frame is a rectangle displayed as a list of columns of equal length, so typeof() returns "list" and its columns can have different types, while in a matrix they cannot.
#
# A factor stores its categories as integer codes, with a levels attribute. This is why typeof(section) is "integer" even if it prints as A and B.


# Part B: Subsetting

score_matrix["S04", "quiz2"]

score_matrix[1:2, , drop = FALSE]

course_record["course"]

course_record[["course"]]

course_record$course

# ANSWER:
#
# `[` keeps the container so that course_record["course"] is a list of length 1.
#
# `[[` extracts the element and returns it, here the character string.
#
# `$` is like `[[` but only takes a name that is typed literally. `[[` can take a variable or a position like course_record[[1]].


# Part C: Vectorized calculations

students$average <- rowMeans(students[, c("quiz1", "quiz2")])

students$excellent <- students$average >= 90

students

section_a_top <- students[students$section == "A" & students$average >= 80, c("student_id", "section", "average")]

section_a_top

average_vector <- students$average

names(average_vector) <- students$student_id

average_vector

# ANSWER:
#
# All these operations are vectorized - they work on the entire vector at once, not one element at a time.
#
# rowMeans() computes all six averages at once, `>=` compares all six to 90 and returns a six-element logical vector, and `&` combines two logical vectors element-wise.
#
# R reuses the single values 90 and 80 across the whole vector, so no index, no loop.


# Problem 2

csv_text <- "sample_id,site,temp_c,ph,status
M01,North,18.2,7.1,ok
M02,South,20.5,,ok
M03,North,NA,6.8,review
M04,East,22.1,7.4,ok
M05,South,19.7,7.0,review
M06,East,23.0,NA,ok
M07,North,17.8,6.9,ok
M08,South,21.2,7.2,ok"


# Part A: Importing data

measurements <- read.csv(text = csv_text, na.strings = c("", "NA"))

head(measurements)

str(measurements)

dim(measurements)

names(measurements)

colSums(is.na(measurements))

measurements_complete <- measurements[complete.cases(measurements), ]

measurements_complete

measurements$sample_id[!complete.cases(measurements)]

# ANSWER:
#
# NA means the value is not known, so a comparison with NA is also not known.
#
# x == NA returns NA, not TRUE or FALSE, because R does not know if an unknown value is equal to anything. Using this inside `[` would index with NA and produce NA rows instead of filtering.
#
# is.na(x) asks if the slot is missing, which always has a definite TRUE/FALSE answer.


# Part B: Transform, filter, and summarize

measurements$site <- factor(measurements$site)

measurements$status <- factor(measurements$status)

levels(measurements$site)

levels(measurements$status)

measurements$temp_f <- measurements$temp_c * 9 / 5 + 32

measurements$ph_below_7 <- measurements$ph < 7

measurements

keep <- complete.cases(measurements[, c("sample_id", "site", "temp_c", "ph", "status")]) &
  measurements$site %in% c("North", "South") &
  measurements$status == "ok"

clean_subset <- measurements[keep, c("sample_id", "site", "temp_c", "temp_f", "ph")]

clean_subset

mean_temp_overall <- mean(measurements$temp_c, na.rm = TRUE)

mean_temp_south <- mean(measurements$temp_c[measurements$site == "South"], na.rm = TRUE)

mean_temp_overall

mean_temp_south

# ANSWER:
#
# factor() orders levels alphabetically by default, so site is East, North, South and status is ok, review.
#
# The `<` comparison returns NA for missing pH, so ph_below_7 stays NA for M02 and M06, instead of being forced to TRUE or FALSE.
#
# na.rm = TRUE removes the missing temperature so the means return a number.


# Part C: Matrix operations

A <- matrix(1:4, nrow = 2)

B <- matrix(5:8, nrow = 2)

A

B

A * B

dim(A * B)

A %*% B

dim(A %*% B)

# ANSWER:
#
# `*` is element-wise multiplication: entry [i,j] is just A[i,j] * B[i,j]. It requires both matrices to have the same shape and returns that shape.
#
# `%*%` is matrix multiplication: entry [i,j] is the dot product of row i of A with column j of B, so it requires ncol(A) == nrow(B) and returns nrow(A) x ncol(B).
#
# Both results are 2 x 2 here, but the numbers are different because each entry of A %*% B sums two products.


# Problem 3

student_id <- paste0("P", sprintf("%02d", 1:8))

scores <- c(95, 82, NA, 67, 74, 88, 59, 91)

student_id

scores


# Part A: Write a grading function

grade_one <- function(
  score,
  a_min = 90,
  b_min = 80,
  c_min = 70,
  d_min = 60
) {
  if (is.na(score)) {
    NA_character_
  } else if (score >= a_min) {
    "A"
  } else if (score >= b_min) {
    "B"
  } else if (score >= c_min) {
    "C"
  } else if (score >= d_min) {
    "D"
  } else {
    "F"
  }
}

grade_one(NA)

grade_one(90)

grade_one(80)

grade_one(85)

grade_one(74)


# Part B: Applying functions with loop

grades <- rep(NA_character_, length(scores))

for (i in seq_along(scores)) {
  grades[i] <- grade_one(scores[i])
}

names(grades) <- student_id

grades

# ANSWER:
#
# i is the position index: on each pass it takes on the next value from seq_along(scores), 1 through 8. It is used to pull one score out of scores and also to write the matching grade into the same slot of grades.


# Part C-1: Function behavior

summarize_scores <- function(x, na.rm = TRUE, digits = 1) {
  c(
    n = length(x),
    missing = sum(is.na(x)),
    mean = round(mean(x, na.rm = na.rm), digits),
    sd = round(sd(x, na.rm = na.rm), digits),
    min = round(min(x, na.rm = na.rm), digits),
    max = round(max(x, na.rm = na.rm), digits)
  )
}

summarize_scores(scores)

summarize_scores(x = scores, na.rm = TRUE, digits = 2)


# Part C-2: Function behavior

plot_scores <- function(x, ...) {
  plot(seq_along(x), x, ...)
}

plot_scores(scores, type = "b", pch = 19, xlab = "Position", ylab = "Score", main = "Student Scores")

# ANSWER:
#
# `...` grabs other arguments and forwards them to plot(), so type, pch, xlab, ylab, and main all work without being named in the definition.
#
# Position 3 is NA so nothing is plotted there and the line connecting points breaks, leaving a gap between 2 and 4.