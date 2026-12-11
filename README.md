# Student Tech Spending and Career Preferences

Mini-project for the course Introduction to Applied Computing using R, Business Information Systems program, Faculty of Commerce, Benha University. Instructor: Dr. Noha Nabawy.

The project works on two small datasets of 100 students from the same faculty. One file holds numbers: weekly study hours, monthly tech spending, GPA, online courses completed and monthly coffee spending. The other holds categorical answers: preferred track, primary operating system, whether the student completed an internship, R proficiency and employment status. The two files are merged on `student_id` and analysed in R.

## Files

- `r_mini_project.R` the full script, commented section by section
- `data/` the two CSV files used in the analysis
- `outputs/` the nine figures and the seven tables the script writes

## What the script does

1. Imports both CSV files with `readr::read_csv` and prints their structure.
2. Merges them on `student_id` and checks for duplicates and missing values.
3. Describes the five numeric variables with mean, median, variance, sd, IQR and range, all with `na.rm = TRUE`, then adds `summary()`, `psych::describe()` and a five number table.
4. Plots the distributions and frequencies: three histograms, two boxplots and four bar charts.
5. Builds the contingency table of preferred track against internship completed with `xtabs()`, computes row and column proportions, and runs a chi-square test of independence with the expected counts, the residuals, Phi and Cramer's V.
6. Writes all the tables to `outputs/` as CSV files.

## Main result

The chi-square test found no significant association between the preferred track and whether a student completed an internship, chi2(3, N = 99) = 4.58, p = .205, Cramer's V = .22. One student has no internship record, so the test runs on 99 of the 100 students.

## How to run it

Open the project folder in RStudio and run `source("r_mini_project.R")`, or from a terminal:

```
Rscript r_mini_project.R
```

The script needs the `readr` and `psych` packages. It writes the figures and tables into `outputs/`, so run it from the project folder to keep the `data/` path working.
