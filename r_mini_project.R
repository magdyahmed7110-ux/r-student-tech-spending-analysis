# ============================================================
# Introduction to Applied Computing using R
# Mini-Project: Student Tech Spending and Career Preferences
#
# Student : Magdy Ahmed
# Program : BIS, Faculty of Commerce, Benha University
# Course  : Introduction to Applied Computing using R (2026/2027)
# Doctor  : Dr. Noha Nabawy
#
# What this script does:
#   1. loads the two CSV files
#   2. merges them on student_id
#   3. does the descriptive statistics and the plots
#   4. runs the chi-square test between preferred_track and
#      internship_completed
#
# Run it from the project folder so the "data/" path works:
#   source("r_mini_project.R")   or   Rscript r_mini_project.R
# ============================================================


# ---------- 1. Environment setup and data import ----------

library(readr)     # read_csv
library(psych)     # describe()

# the two files sit in the data/ folder of the project
num_data <- read_csv("data/Student_Tech_Spending_Numeric.csv")
cat_data <- read_csv("data/Student_Career_Preferences_Categorical.csv")

# check the structures. View() only works inside RStudio,
# so I only call it when I am running interactively
names(num_data)
names(cat_data)

print(num_data)
print(cat_data)

if (interactive()) View(num_data)
if (interactive()) View(cat_data)

str(num_data)
str(cat_data)

# how many rows each file has
nrow(num_data)
nrow(cat_data)


# ---------- 2. Horizontal merge and cleaning ----------

# both files have the same 100 students in the same order,
# but merge() is safer than cbind because it matches on the key
merged <- merge(num_data, cat_data, by = "student_id")

# turn it into a normal data frame, tibbles are a bit awkward
# with some of the base R functions below
merged <- as.data.frame(merged)

dim(merged)
head(merged)

# how many missing values are there per column?
colSums(is.na(merged))

# which students have a missing value
merged[!complete.cases(merged), c("student_id", "weekly_study_hours",
                                  "monthly_tech_spending_usd", "gpa")]

# The missing values are kept in the data frame and handled with
# na.rm = TRUE inside every function below, that is what the
# assignment asks for. Dropping the rows with na.omit() would
# lose information from the columns that are complete.

# quick check that the key column has no duplicates after merging
any(duplicated(merged$student_id))


# ---------- 3. Exploratory data analysis ----------

# central tendency and dispersion, one variable at a time.
# na.rm = TRUE is on every call because of the NA values.

# weekly study hours
mean(merged$weekly_study_hours, na.rm = TRUE)
median(merged$weekly_study_hours, na.rm = TRUE)
var(merged$weekly_study_hours, na.rm = TRUE)
sd(merged$weekly_study_hours, na.rm = TRUE)
IQR(merged$weekly_study_hours, na.rm = TRUE)
range(merged$weekly_study_hours, na.rm = TRUE)

# monthly tech spending
mean(merged$monthly_tech_spending_usd, na.rm = TRUE)
median(merged$monthly_tech_spending_usd, na.rm = TRUE)
var(merged$monthly_tech_spending_usd, na.rm = TRUE)
sd(merged$monthly_tech_spending_usd, na.rm = TRUE)
IQR(merged$monthly_tech_spending_usd, na.rm = TRUE)
range(merged$monthly_tech_spending_usd, na.rm = TRUE)

# gpa
mean(merged$gpa, na.rm = TRUE)
median(merged$gpa, na.rm = TRUE)
var(merged$gpa, na.rm = TRUE)
sd(merged$gpa, na.rm = TRUE)
IQR(merged$gpa, na.rm = TRUE)
range(merged$gpa, na.rm = TRUE)

# the same numbers for all five variables in one table,
# easier to read than the lines above
num_vars <- c("weekly_study_hours", "monthly_tech_spending_usd", "gpa",
              "online_courses_completed", "monthly_coffee_spending_usd")

desc <- data.frame()
for (v in num_vars) {
  x <- merged[[v]]
  row <- data.frame(
    variable  = v,
    n_valid   = sum(!is.na(x)),
    n_missing = sum(is.na(x)),
    mean      = mean(x, na.rm = TRUE),
    median    = median(x, na.rm = TRUE),
    variance  = var(x, na.rm = TRUE),
    sd        = sd(x, na.rm = TRUE),
    iqr       = IQR(x, na.rm = TRUE),
    min       = min(x, na.rm = TRUE),
    max       = max(x, na.rm = TRUE)
  )
  desc <- rbind(desc, row)
}

# round only for display, the values above stay exact
desc_rounded <- desc
desc_rounded[, 4:10] <- round(desc_rounded[, 4:10], 2)
print(desc_rounded)

# 5-number summary for each variable
summary(merged[, num_vars])

# psych::describe() gives skew and kurtosis as well, useful to see
# if the distributions are roughly symmetric
describe(merged[, num_vars])

# coefficient of variation, helps comparing variables that are on
# very different scales (spending in dollars vs gpa)
round(desc$sd / desc$mean * 100, 1)


# ---------- 4. Visualization ----------

# all figures are written to outputs/ so they can be pasted in the report
dir.create("outputs", showWarnings = FALSE)

# 4.1 histogram of weekly study hours
png("outputs/fig1_hist_study_hours.png", width = 1400, height = 900, res = 150)
hist(merged$weekly_study_hours,
     main = "Distribution of Weekly Study Hours",
     xlab = "Weekly study hours",
     col = "steelblue",
     border = "white")
abline(v = mean(merged$weekly_study_hours, na.rm = TRUE), col = "red", lwd = 2)
dev.off()

# 4.2 histogram of monthly tech spending
# the distribution has a long right tail, so I add the mean line
# to show it sits to the right of the bulk of the data
png("outputs/fig2_hist_tech_spending.png", width = 1400, height = 900, res = 150)
hist(merged$monthly_tech_spending_usd,
     main = "Distribution of Monthly Tech Spending",
     xlab = "Monthly tech spending (USD)",
     col = "darkseagreen",
     border = "white")
abline(v = mean(merged$monthly_tech_spending_usd, na.rm = TRUE), col = "red", lwd = 2)
dev.off()

# 4.3 histogram of gpa
png("outputs/fig3_hist_gpa.png", width = 1400, height = 900, res = 150)
hist(merged$gpa,
     main = "Distribution of GPA",
     xlab = "GPA",
     col = "khaki",
     border = "white",
     breaks = 12)
dev.off()

# 4.4 boxplot of gpa by preferred track
png("outputs/fig4_box_gpa_by_track.png", width = 1500, height = 1000, res = 150)
par(mar = c(11, 4.5, 3, 1))   # more room at the bottom for the long labels
boxplot(gpa ~ preferred_track, data = merged,
        main = "GPA by Preferred Track",
        xlab = "Preferred track",
        ylab = "GPA",
        col = "lightblue",
        las = 2,
        cex.axis = 0.8)
dev.off()

# 4.5 boxplot of coffee spending by internship status,
# a categorical split with only two groups
png("outputs/fig5_box_coffee_by_internship.png", width = 1400, height = 900, res = 150)
boxplot(monthly_coffee_spending_usd ~ internship_completed, data = merged,
        main = "Monthly Coffee Spending by Internship Status",
        xlab = "Completed an internship",
        ylab = "Monthly coffee spending (USD)",
        col = c("salmon", "lightgreen"))
dev.off()

# 4.6 bar chart of the preferred track frequencies
png("outputs/fig6_bar_track.png", width = 1500, height = 1000, res = 150)
par(mar = c(11, 4.5, 3, 1))
barplot(table(merged$preferred_track),
        main = "Number of Students per Preferred Track",
        xlab = "Preferred track",
        ylab = "Number of students",
        col = "skyblue",
        las = 2,
        cex.axis = 0.8)
dev.off()

# 4.7 bar chart of operating system
png("outputs/fig7_bar_os.png", width = 1400, height = 900, res = 150)
barplot(table(merged$primary_os),
        main = "Operating System Used by Students",
        xlab = "Primary operating system",
        ylab = "Number of students",
        col = "plum")
dev.off()

# 4.8 bar chart of r proficiency
png("outputs/fig8_bar_proficiency.png", width = 1400, height = 900, res = 150)
barplot(table(merged$r_proficiency_level),
        main = "Self-reported R Proficiency Level",
        xlab = "R proficiency",
        ylab = "Number of students",
        col = "coral")
dev.off()

# 4.9 grouped bar chart: internship status inside each track
# internship_completed goes first so the bars are grouped by track
png("outputs/fig9_bar_internship_by_track.png", width = 1500, height = 1000, res = 150)
par(mar = c(11, 4.5, 3, 1))
barplot(table(merged$internship_completed, merged$preferred_track),
        beside = TRUE,
        legend.text = TRUE,
        args.legend = list(x = "topright", bty = "n", title = "Internship"),
        main = "Internship Completion by Preferred Track",
        xlab = "Preferred track",
        ylab = "Number of students",
        col = c("grey70", "steelblue"),
        ylim = c(0, 26),
        las = 2,
        cex.axis = 0.8)
dev.off()

# frequency tables as numbers, the plots above only show them as bars
table(merged$preferred_track)
table(merged$primary_os)
table(merged$internship_completed)
table(merged$r_proficiency_level)
table(merged$employment_status)


# ---------- 5. Chi-square test of independence ----------

# research question: is internship completion related to the track
# the student prefers?
# H0: the two variables are independent
# H1: they are not independent

# 2D contingency table. xtabs drops the one student who has a
# missing value in internship_completed, so n = 99 here
cont_table <- xtabs(~ preferred_track + internship_completed, data = merged)
print(cont_table)

# check the margins, should add up to 99
addmargins(cont_table)

# row proportions: what share of each track completed an internship
prop.table(cont_table, margin = 1)

# column proportions: the track mix inside "No" and inside "Yes"
prop.table(cont_table, margin = 2)

# overall proportions
prop.table(cont_table)

# expected counts under independence, before running the test
# (they are also available as chisq$expected afterwards)
n_total <- sum(cont_table)
expected_manual <- outer(rowSums(cont_table), colSums(cont_table)) / n_total
round(expected_manual, 2)

# the test itself. correct = FALSE because with a 4x2 table the
# Yates correction does not apply anyway, but I keep it explicit
chi <- chisq.test(cont_table, correct = FALSE)
print(chi)

chi$observed
chi$expected
chi$residuals

# rule of thumb: all expected counts should be 5 or more
min(chi$expected)
sum(chi$expected < 5)

# effect size.
# phi only makes sense for a 2x2 table, but for a 4x2 table the
# smallest dimension minus 1 is also 1, so phi and Cramer's V come
# out the same. I report Cramer's V because that is the correct
# name for tables bigger than 2x2.
chi_stat <- as.numeric(chi$statistic)
phi <- sqrt(chi_stat / n_total)
cramers_v <- sqrt(chi_stat / (n_total * (min(dim(cont_table)) - 1)))
phi
cramers_v

# p-value in APA style (no leading zero, three decimals)
p_value <- chi$p.value
if (p_value < 0.001) {
  p_text <- "p < .001"
} else {
  p_text <- paste0("p = ", sub("^0", "", sprintf("%.3f", p_value)))
}
p_text

# build the APA sentence from the numbers so there is no risk of
# copying a digit wrong into the report
apa_sentence <- paste0(
  "A chi-square test of independence showed ",
  ifelse(p_value < 0.05, "a significant", "no significant"),
  " association between preferred track and internship completion, ",
  "chi2(", chi$parameter, ", N = ", n_total, ") = ",
  sprintf("%.2f", chi_stat), ", ", p_text,
  ", Cramer's V = ", sprintf("%.2f", cramers_v), "."
)
cat(apa_sentence, "\n")


# ---------- 6. Save the tables for the report ----------

write.csv(desc_rounded, "outputs/table_descriptives.csv", row.names = FALSE)
write.csv(as.data.frame.matrix(cont_table), "outputs/table_observed.csv")
write.csv(round(as.data.frame.matrix(chi$expected), 2), "outputs/table_expected.csv")
write.csv(round(as.data.frame.matrix(chi$residuals), 2), "outputs/table_residuals.csv")
write.csv(round(prop.table(cont_table, 1), 3), "outputs/table_row_prop.csv")
write.csv(round(prop.table(cont_table, 2), 3), "outputs/table_col_prop.csv")

chisq_out <- data.frame(
  chi_square = chi_stat,
  df         = as.numeric(chi$parameter),
  p_value    = p_value,
  n          = n_total,
  min_expected = min(chi$expected),
  phi        = phi,
  cramers_v  = cramers_v
)
write.csv(chisq_out, "outputs/table_chisq.csv", row.names = FALSE)

# five number summaries as a table too
write.csv(round(as.data.frame(t(apply(merged[, num_vars], 2, fivenum))), 2),
          "outputs/table_fivenum.csv")

cat("\nDone. Figures and tables are in outputs/.\n")
sessionInfo()
