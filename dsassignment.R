
# ==========================================================
# DATA ANALYTICS LAB - FINAL CORRECTED PROGRAM
# ALL FIVE EXPERIMENTS WITH PDF OUTPUT
# ==========================================================

rm(list = ls())
graphics.off()

options(
  repos = c(CRAN = "https://cloud.r-project.org"),
  timeout = 300,
  width = 100
)

# ==========================================================
# INSTALL REQUIRED PACKAGES
# ==========================================================

packages <- c(
  "moments", "caret", "e1071", "rpart",
  "ResourceSelection", "pROC", "AmesHousing", "class"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

set.seed(123)

# ==========================================================
# PDF OUTPUT SETTINGS
# ==========================================================

desktop <- file.path(Sys.getenv("USERPROFILE"), "Desktop")

if (!dir.exists(desktop)) {
  desktop <- getwd()
}

output <- file.path(
  desktop,
  "Data_Analytics_Lab_FINAL_CORRECTED.pdf"
)

pdf(output, width = 11.7, height = 8.3, onefile = TRUE)

pdf_device <- dev.cur()

# Reset graphical parameters

reset_plot <- function() {
  par(
    mfrow = c(1, 1),
    mar = c(4.5, 4.5, 3, 2),
    oma = c(0, 0, 0, 0),
    xpd = FALSE,
    cex = 1,
    cex.main = 1.2,
    cex.axis = 1,
    cex.lab = 1
  )
}

# Function to save numerical output in PDF

report <- function(heading, expression) {

  lines <- capture.output(expression)

  if (length(lines) == 0) {
    lines <- "No output available"
  }

  lines <- unlist(lapply(lines, function(x) {
    if (nchar(x) > 105) {
      strwrap(x, width = 105, exdent = 2)
    } else {
      x
    }
  }))

  cat("\n", heading, "\n")
  cat(paste(lines, collapse = "\n"), "\n")

  pages <- split(
    lines,
    ceiling(seq_along(lines) / 32)
  )

  for (i in seq_along(pages)) {

    reset_plot()

    par(mar = c(1, 1, 4, 1))

    plot.new()

    title(
      main = paste0(
        heading, " (", i, "/", length(pages), ")"
      ),
      font.main = 2,
      cex.main = 1.2
    )

    text(
      x = 0.02,
      y = 0.96 -
        (seq_along(pages[[i]]) - 1) * 0.029,
      labels = pages[[i]],
      adj = c(0, 0.5),
      family = "mono",
      cex = 0.75
    )
  }

  reset_plot()
}

# Import dataset from web storage

read_web <- function(urls, required) {

  for (u in urls) {

    d <- try(
      read.csv(
        u,
        na.strings = c("", "NA"),
        stringsAsFactors = FALSE
      ),
      silent = TRUE
    )

    if (!inherits(d, "try-error")) {

      if (all(required %in% names(d))) {
        return(d)
      }
    }
  }

  stop("Dataset download failed or required columns missing.")
}

# Training and testing partition

split_rows <- function(y, p = 0.7) {

  set.seed(123)

  as.vector(
    caret::createDataPartition(
      y,
      p = p,
      list = FALSE
    )
  )
}

# Calculate statistical mode

get_mode <- function(x) {

  x <- x[!is.na(x)]

  u <- unique(x)

  u[which.max(tabulate(match(x, u)))]
}

# Transparent colors

transparent <- function(x, alpha = 0.5) {
  adjustcolor(x, alpha.f = alpha)
}

# Species colors

species_colors <- c(
  setosa = "red",
  versicolor = "darkgreen",
  virginica = "blue"
)

# ==========================================================
# COVER PAGE
# ==========================================================

plot.new()

text(
  0.5, 0.85,
  "DATA ANALYTICS LAB",
  cex = 3,
  font = 2
)

text(
  0.5, 0.67,
  "R PROGRAMMING",
  cex = 2,
  font = 2
)

text(
  0.5, 0.48,
  "Experiments 1 to 5",
  cex = 1.8
)

text(
  0.5, 0.3,
  "Statistical Analysis and Machine Learning",
  cex = 1.3
)

text(
  0.5, 0.12,
  paste("Date:", Sys.Date())
)

reset_plot()

# ==========================================================
# Q1. DATA IMPORT, PREPROCESSING AND DESCRIPTIVE STATISTICS
# DATASET: TITANIC
# ==========================================================

cat("\n========== EXPERIMENT 1 ==========\n")

titanic <- read_web(
  urls = c(
    "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"
  ),
  required = c(
    "Age", "Fare", "Cabin",
    "Embarked", "SibSp", "Parch"
  )
)

# Dataset information

report("Q1 - Titanic Dataset Information", {

  print(head(titanic))
  str(titanic)
  print(dim(titanic))
  print(summary(titanic))
})

# Identify missing values and duplicate records

report("Q1 - Missing Values and Duplicate Records", {

  print(colSums(is.na(titanic)))

  cat(
    "\nDuplicate records:",
    sum(duplicated(titanic)),
    "\n"
  )
})

# Remove duplicate records

titanic <- unique(titanic)

# Handle numerical missing values

titanic$Age[is.na(titanic$Age)] <-
  median(titanic$Age, na.rm = TRUE)

titanic$Fare[is.na(titanic$Fare)] <-
  median(titanic$Fare, na.rm = TRUE)

# Handle categorical missing values

titanic$Cabin[is.na(titanic$Cabin)] <-
  "Unknown"

titanic$Embarked[is.na(titanic$Embarked)] <-
  get_mode(titanic$Embarked)

report("Q1 - Missing Values After Preprocessing", {

  print(colSums(is.na(titanic)))
  print(dim(titanic))
})

# Calculate descriptive statistics

descriptive <- function(x) {

  c(
    Mean = mean(x),
    Median = median(x),
    Mode = get_mode(x),
    Variance = var(x),
    Standard_Deviation = sd(x),
    Skewness = moments::skewness(x),
    Kurtosis = moments::kurtosis(x)
  )
}

stats_result <- sapply(
  titanic[, c("Age", "Fare", "SibSp", "Parch")],
  descriptive
)

report("Q1 - Descriptive Statistics", {

  print(round(stats_result, 4))
})

# IQR outlier detection

before <- titanic[, c("Age", "Fare")]

after <- before

iqr_bounds <- function(x) {

  q1 <- quantile(x, 0.25, names = FALSE)

  q3 <- quantile(x, 0.75, names = FALSE)

  iqr <- q3 - q1

  c(
    Q1 = q1,
    Q3 = q3,
    IQR = iqr,
    Lower = q1 - 1.5 * iqr,
    Upper = q3 + 1.5 * iqr
  )
}

age_bounds <- iqr_bounds(before$Age)

fare_bounds <- iqr_bounds(before$Fare)

age_outliers <- before$Age[
  before$Age < age_bounds["Lower"] |
  before$Age > age_bounds["Upper"]
]

fare_outliers <- before$Fare[
  before$Fare < fare_bounds["Lower"] |
  before$Fare > fare_bounds["Upper"]
]

# Handle outliers using capping

after$Age <- pmin(
  pmax(before$Age, age_bounds["Lower"]),
  age_bounds["Upper"]
)

after$Fare <- pmin(
  pmax(before$Fare, fare_bounds["Lower"]),
  fare_bounds["Upper"]
)

titanic$Age <- after$Age
titanic$Fare <- after$Fare

report("Q1 - IQR Outlier Analysis", {

  print(rbind(
    Age = age_bounds,
    Fare = fare_bounds
  ))

  cat("\nAge outliers:", length(age_outliers), "\n")

  cat("Fare outliers:", length(fare_outliers), "\n")

  cat("Records retained:", nrow(titanic), "\n")

  print(summary(after))
})

# Graph 1: Before and after outlier handling

par(
  mfrow = c(1, 2),
  mar = c(4, 4, 3, 1)
)

boxplot(
  before,
  col = c("skyblue", "salmon"),
  main = "BEFORE outlier handling"
)

boxplot(
  after,
  col = c("skyblue", "salmon"),
  main = "AFTER outlier handling (capping)"
)

reset_plot()

# ==========================================================
# Q2. EXPLORATORY DATA ANALYSIS AND DATA VISUALIZATION
# DATASET: IRIS
# ==========================================================

cat("\n========== EXPERIMENT 2 ==========\n")

iris_data <- read_web(
  urls = c(
    "https://raw.githubusercontent.com/mwaskom/seaborn-data/master/iris.csv"
  ),
  required = c(
    "sepal_length",
    "sepal_width",
    "petal_length",
    "petal_width",
    "species"
  )
)

iris_data <- iris_data[, c(
  "sepal_length",
  "sepal_width",
  "petal_length",
  "petal_width",
  "species"
)]

names(iris_data) <- c(
  "Sepal.Length",
  "Sepal.Width",
  "Petal.Length",
  "Petal.Width",
  "Species"
)

iris_data <- na.omit(iris_data)

iris_data$Species <- factor(
  iris_data$Species,
  levels = c(
    "setosa", "versicolor", "virginica"
  )
)

X <- iris_data[, 1:4]

sp <- iris_data$Species

cols <- unname(
  species_colors[as.character(sp)]
)

report("Q2 - Iris Dataset Information", {

  print(head(iris_data))
  str(iris_data)
  print(dim(iris_data))
  print(summary(iris_data))
})

# ==========================================================
# Graph 2: Six-panel visualization
# ==========================================================

par(
  mfrow = c(2, 3),
  mar = c(4, 4, 3, 1),
  cex.main = 0.85
)

# Histogram - Sepal Length

hist(
  X$Sepal.Length,
  breaks = 8,
  col = "steelblue",
  border = "white",
  main = "Histogram: Sepal Length",
  xlab = "Sepal.Length"
)

# Histogram - Petal Length

hist(
  X$Petal.Length,
  breaks = 12,
  col = "orange",
  border = "white",
  main = "Histogram: Petal Length",
  xlab = "Petal.Length"
)

# Histogram - Petal Width

hist(
  X$Petal.Width,
  breaks = 12,
  col = "seagreen",
  border = "white",
  main = "Histogram: Petal Width",
  xlab = "Petal.Width"
)

# Boxplot - Petal Length

boxplot(
  Petal.Length ~ Species,
  data = iris_data,
  col = species_colors,
  main = "Box Plot: Petal Length by Species",
  xlab = "Species",
  ylab = "Petal.Length"
)

# Boxplot - Sepal Width

boxplot(
  Sepal.Width ~ Species,
  data = iris_data,
  col = species_colors,
  main = "Box Plot: Sepal Width by Species",
  xlab = "Species",
  ylab = "Sepal.Width"
)

# Density plot

d1 <- density(X$Petal.Width[sp == "setosa"])

d2 <- density(X$Petal.Width[sp == "versicolor"])

d3 <- density(X$Petal.Width[sp == "virginica"])

plot(
  d1,
  col = "red",
  lwd = 1.5,
  xlim = c(0, 3),
  ylim = c(0, max(d1$y, d2$y, d3$y)),
  main = "Density Plot: Petal Width by Species",
  xlab = "Petal.Width"
)

lines(d2, col = "darkgreen", lwd = 1.5)

lines(d3, col = "blue", lwd = 1.5)

legend(
  "topright",
  legend = levels(sp),
  col = species_colors,
  lty = 1,
  cex = 0.65
)

reset_plot()

# ==========================================================
# Graph 3: Scatter plot
# ==========================================================

plot(
  X$Sepal.Length,
  X$Petal.Length,
  col = cols,
  pch = 19,
  main = "Scatter Plot of Iris Dataset",
  xlab = "Sepal.Length",
  ylab = "Petal.Length"
)

legend(
  "topleft",
  legend = levels(sp),
  col = species_colors,
  pch = 19
)

# ==========================================================
# Graph 4: Scatter plot matrix
# ==========================================================

pairs(
  X,
  col = cols,
  pch = 19,
  main = "Scatter Plot Matrix of Iris Dataset"
)

reset_plot()

# ==========================================================
# Graph 5: Bubble chart
# ==========================================================

plot(
  X$Sepal.Length,
  X$Petal.Length,
  pch = 21,
  bg = transparent(cols, 0.5),
  col = transparent(cols, 0.3),
  cex = 0.2 + 2 * X$Petal.Width,
  main = "Bubble Chart (bubble size = Petal Width)",
  xlab = "Sepal.Length",
  ylab = "Petal.Length"
)

legend(
  "topleft",
  legend = levels(sp),
  col = species_colors,
  pch = 19
)

# ==========================================================
# Graph 6: Parallel coordinate plot
# ==========================================================

scaled <- sapply(X, function(x) {

  (x - min(x)) / (max(x) - min(x))
})

plot(
  1:4,
  rep(0, 4),
  type = "n",
  ylim = c(-0.07, 1.18),
  xaxt = "n",
  yaxt = "n",
  xlab = "",
  ylab = "",
  main = "Parallel Coordinate Plot of Iris"
)

axis(
  1,
  at = 1:4,
  labels = names(X)
)

abline(v = 1:4, col = "grey85")

for (i in seq_len(nrow(X))) {

  lines(
    1:4,
    scaled[i, ],
    col = transparent(cols[i], 0.6),
    lwd = 0.6
  )
}

text(
  1:4,
  1.045,
  sapply(X, max),
  cex = 0.8
)

text(
  1:4,
  -0.035,
  sapply(X, min),
  cex = 0.8
)

legend(
  "top",
  legend = levels(sp),
  col = species_colors,
  lty = 1,
  horiz = TRUE,
  bty = "n",
  cex = 0.85
)

# ==========================================================
# Graph 7: Standardized Andrews curves
# ==========================================================

t <- seq(-pi, pi, length.out = 300)

basis <- rbind(
  rep(1 / sqrt(2), length(t)),
  sin(t),
  cos(t),
  sin(2 * t)
)

standardized <- scale(X)

curves <- standardized %*% basis

matplot(
  t,
  t(curves),
  type = "l",
  lty = 1,
  lwd = 0.6,
  col = transparent(cols, 0.65),
  main = "Andrews Curves of Iris Dataset",
  xlab = "t",
  ylab = "f(t)"
)

legend(
  "topright",
  legend = levels(sp),
  col = species_colors,
  lty = 1,
  cex = 0.9
)

# ==========================================================
# Graph 8: Min-max scaled Andrews curves
# ==========================================================

curves2 <- scaled %*% basis

matplot(
  t,
  t(curves2),
  type = "l",
  lty = 1,
  col = cols,
  ylim = c(-10, 10),
  main = "Andrews Curves - Min-Max Scaling",
  xlab = "t",
  ylab = "f(t)"
)

# Correlation matrix

cor_matrix <- cor(X)

report("Q2 - Correlation Matrix", {

  print(round(cor_matrix, 3))

  cat(
    "\nPetal Length and Petal Width:",
    round(cor_matrix[3, 4], 3),
    "\nStrong positive correlation.\n"
  )

  cat(
    "\nSepal Width and Petal Length:",
    round(cor_matrix[2, 3], 3),
    "\nNegative correlation.\n"
  )

  cat(
    "\nSepal Length and Petal Length:",
    round(cor_matrix[1, 3], 3),
    "\nStrong positive correlation.\n"
  )
})

# ==========================================================
# Graph 9: Correlation heatmap
# ==========================================================

par(mar = c(6, 8, 3, 2))

image(
  1:4,
  1:4,
  t(cor_matrix[4:1, ]),
  col = colorRampPalette(
    c("blue", "white", "red")
  )(101),
  zlim = c(-1, 1),
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Correlation Heatmap"
)

axis(
  1,
  at = 1:4,
  labels = names(X)
)

axis(
  2,
  at = 1:4,
  labels = rev(names(X)),
  las = 1
)

for (i in 1:4) {

  for (j in 1:4) {

    text(
      j,
      5 - i,
      sprintf("%.2f", cor_matrix[i, j]),
      col = ifelse(
        abs(cor_matrix[i, j]) > 0.75,
        "white",
        "black"
      ),
      cex = 1.1
    )
  }
}

box()

reset_plot()

# ==========================================================
# Q3. SIMPLE AND MULTIPLE LINEAR REGRESSION
# DATASET: AMES HOUSING
# ==========================================================

cat("\n========== EXPERIMENT 3 ==========\n")

# Import housing dataset

housing_raw <- try(

  read.delim(
    "https://jse.amstat.org/v19n3/decock/AmesHousing.txt",
    header = TRUE,
    check.names = FALSE
  ),

  silent = TRUE
)

# Normalize column names

normalize_names <- function(x) {

  gsub(
    "[^a-z0-9]",
    "",
    tolower(x)
  )
}

required_housing <- c(
  "saleprice",
  "grlivarea",
  "yearbuilt",
  "yrsold",
  "overallqual"
)

# Validate housing dataset

valid_housing <- function(d) {

  if (inherits(d, "try-error")) {
    return(FALSE)
  }

  if (!is.data.frame(d)) {
    return(FALSE)
  }

  n <- normalize_names(names(d))

  all(required_housing %in% n) &&
    any(c("bedroom", "bedroomabvgr") %in% n)
}

# Alternative web source

if (!valid_housing(housing_raw)) {

  housing_raw <- try(

    read.csv(
      "https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/master/csv/AmesHousing/ames_raw.csv",
      check.names = FALSE
    ),

    silent = TRUE
  )
}

housing_source <- "Web storage"

# Package fallback

if (!valid_housing(housing_raw)) {

  housing_raw <- as.data.frame(
    AmesHousing::ames_raw
  )

  housing_source <- "AmesHousing package fallback"
}

stopifnot(valid_housing(housing_raw))

# Extract required columns

get_column <- function(data, candidates) {

  n <- normalize_names(names(data))

  pos <- which(n %in% candidates)

  if (length(pos) == 0) {

    stop(
      "Required housing column missing: ",
      paste(candidates, collapse = ", ")
    )
  }

  data[[pos[1]]]
}

to_numeric <- function(x) {
  as.numeric(as.character(x))
}

# Construct housing price dataset

house <- data.frame(

  Price = to_numeric(
    get_column(housing_raw, "saleprice")
  ),

  Area = to_numeric(
    get_column(housing_raw, "grlivarea")
  ),

  Bedrooms = to_numeric(
    get_column(
      housing_raw,
      c("bedroom", "bedroomabvgr")
    )
  ),

  Age = to_numeric(
    get_column(housing_raw, "yrsold")
  ) - to_numeric(
    get_column(housing_raw, "yearbuilt")
  ),

  Quality = to_numeric(
    get_column(housing_raw, "overallqual")
  )
)

# Correct missing and invalid values

original_records <- nrow(house)

house <- na.omit(house)

missing_removed <- original_records - nrow(house)

invalid_age <- sum(house$Age < 0)

# Remove records with negative age

house <- house[house$Age >= 0, ]

# Remove any non-finite values

house <- house[
  apply(is.finite(as.matrix(house)), 1, all),
]

rownames(house) <- NULL

stopifnot(
  nrow(house) > 100,
  all(house$Age >= 0),
  all(is.finite(as.matrix(house)))
)

report("Q3 - Correct Housing Price Dataset", {

  cat("Dataset source:", housing_source, "\n")

  cat("Original records:", original_records, "\n")

  cat("Missing records removed:", missing_removed, "\n")

  cat("Negative age records removed:", invalid_age, "\n")

  cat("Final records:", nrow(house), "\n\n")

  print(head(house))
  print(dim(house))
  print(summary(house))
})

report("Q3 - Relationship Between Variables", {

  print(round(cor(house), 3))

  cat(
    "\nPositive correlations indicate variables that",
    "increase together.\n"
  )

  cat(
    "Negative correlations indicate variables that",
    "move in opposite directions.\n"
  )
})

# Split training and testing data

house_idx <- split_rows(
  house$Price,
  p = 0.8
)

house_train <- house[house_idx, ]

house_test <- house[-house_idx, ]

report("Q3 - Training and Testing Partition", {

  cat("Training records:", nrow(house_train), "\n")

  cat("Testing records:", nrow(house_test), "\n")
})

# Simple Linear Regression

slr <- lm(
  Price ~ Area,
  data = house_train
)

report("Q3 - Simple Linear Regression", {

  print(summary(slr))
})

# Multiple Linear Regression

mlr <- lm(
  Price ~ Area + Bedrooms + Age + Quality,
  data = house_train
)

report("Q3 - Multiple Linear Regression", {

  print(summary(mlr))
})

# ==========================================================
# Graph 10: Simple Linear Regression
# ==========================================================

plot(
  house_train$Area,
  house_train$Price,
  pch = 19,
  cex = 0.6,
  col = transparent("steelblue", 0.45),
  main = "Simple Linear Regression",
  xlab = "Area (Square Feet)",
  ylab = "House Price"
)

abline(
  slr,
  col = "red",
  lwd = 2
)

# Predict housing prices

slr_pred <- predict(
  slr,
  newdata = house_test
)

mlr_pred <- predict(
  mlr,
  newdata = house_test
)

# Regression model evaluation

evaluate_regression <- function(model, actual, pred) {

  c(
    R_Squared = summary(model)$r.squared,

    Adjusted_R_Squared =
      summary(model)$adj.r.squared,

    MAE = mean(abs(actual - pred)),

    RMSE = sqrt(mean((actual - pred)^2))
  )
}

regression_results <- rbind(

  Simple_Regression =
    evaluate_regression(
      slr,
      house_test$Price,
      slr_pred
    ),

  Multiple_Regression =
    evaluate_regression(
      mlr,
      house_test$Price,
      mlr_pred
    )
)

best_regression <- rownames(regression_results)[
  which.min(regression_results[, "RMSE"])
]

report("Q3 - Regression Model Comparison", {

  print(round(regression_results, 4))

  cat("\nR-squared: Training data.\n")

  cat("MAE and RMSE: Testing data.\n")

  cat(
    "\nBest Model Based on RMSE:",
    best_regression,
    "\n"
  )
})

# ==========================================================
# Graph 11: Simple regression residual analysis
# CORRECTED HEADING
# ==========================================================

par(
  mfrow = c(2, 2),
  mar = c(4, 4, 3, 1),
  oma = c(0, 0, 3, 0)
)

plot(
  slr,
  which = c(1, 2, 3, 5),
  pch = 1,
  cex = 0.5,
  sub.caption = ""
)

mtext(
  "Simple Linear Regression - Residual Analysis",
  outer = TRUE,
  line = 1,
  font = 2,
  cex = 1.2
)

reset_plot()

# ==========================================================
# Graph 12: Multiple regression residual analysis
# CORRECTED HEADING
# ==========================================================

par(
  mfrow = c(2, 2),
  mar = c(4, 4, 3, 1),
  oma = c(0, 0, 3, 0)
)

plot(
  mlr,
  which = c(1, 2, 3, 5),
  pch = 1,
  cex = 0.5,
  sub.caption = ""
)

mtext(
  "Multiple Linear Regression - Residual Analysis",
  outer = TRUE,
  line = 1,
  font = 2,
  cex = 1.2
)

reset_plot()

# ==========================================================
# Graph 13: Additional residual analysis
# ==========================================================

par(
  mfrow = c(1, 3),
  mar = c(4, 4, 3, 1)
)

r <- residuals(mlr)

# Residuals vs fitted

plot(
  fitted(mlr),
  r,
  pch = 16,
  cex = 0.5,
  col = transparent("black", 0.35),
  main = "Residuals vs Fitted",
  xlab = "Fitted Values",
  ylab = "Residuals"
)

abline(
  h = 0,
  col = "red",
  lwd = 2
)

# Histogram of residuals

hist(
  r,
  breaks = 30,
  col = "lightblue",
  main = "Histogram of Residuals",
  xlab = "Residuals"
)

# Normal Q-Q plot

qqnorm(
  r,
  main = "Normal Q-Q Plot",
  pch = 19,
  cex = 0.5
)

qqline(
  r,
  col = "red",
  lwd = 2
)

reset_plot()

# ==========================================================
# Graph 14: Actual vs predicted house prices
# ==========================================================

price_limits <- range(
  c(house_test$Price, mlr_pred)
)

plot(
  house_test$Price,
  mlr_pred,
  pch = 19,
  col = transparent("steelblue", 0.5),
  xlim = price_limits,
  ylim = price_limits,
  main = "Actual vs Predicted House Prices",
  xlab = "Actual Price",
  ylab = "Predicted Price"
)

abline(
  0, 1,
  col = "red",
  lwd = 2
)

report("Q3 - Residual Analysis Interpretation", {

  cat(
    "Residual plots assess the linearity and",
    "constant variance assumptions.\n\n"
  )

  cat(
    "The Q-Q plots assess the normality",
    "of residuals.\n\n"
  )

  cat(
    "Residuals vs leverage plots identify",
    "potentially influential observations.\n\n"
  )

  cat(
    "Visible deviations and changing residual spread",
    "suggest that regression assumptions may",
    "not be fully satisfied.\n"
  )
})

# ==========================================================
# Q4. LOGISTIC REGRESSION AND MODEL EVALUATION
# DATASET: UCLA BINARY ADMISSION
# ==========================================================

cat("\n========== EXPERIMENT 4 ==========\n")

admission <- read_web(
  urls = c(
    "https://stats.oarc.ucla.edu/stat/data/binary.csv",
    "https://stats.idre.ucla.edu/stat/data/binary.csv"
  ),
  required = c(
    "admit", "gre", "gpa", "rank"
  )
)

admission <- na.omit(admission)

admission$rank <- factor(admission$rank)

report("Q4 - Admission Dataset Information", {

  print(head(admission))
  str(admission)
  print(dim(admission))
  print(summary(admission))
})

# Split training and testing data

admission_idx <- split_rows(
  factor(admission$admit),
  p = 0.7
)

admission_train <- admission[admission_idx, ]

admission_test <- admission[-admission_idx, ]

# Logistic Regression model

logit <- glm(
  admit ~ gre + gpa + rank,
  data = admission_train,
  family = binomial()
)

report("Q4 - Logistic Regression and Odds Ratios", {

  print(summary(logit))

  cat("\nRegression Coefficients:\n")

  print(coef(logit))

  cat("\nOdds Ratios:\n")

  print(exp(coef(logit)))

  cat("\nStatistical Significance:\n")

  print(drop1(logit, test = "Chisq"))
})

# Null model

null_model <- glm(
  admit ~ 1,
  data = admission_train,
  family = binomial()
)

# Likelihood Ratio Test

lrt <- anova(
  null_model,
  logit,
  test = "Chisq"
)

# Hosmer-Lemeshow Test

hl <- ResourceSelection::hoslem.test(
  admission_train$admit,
  fitted(logit),
  g = 10
)

report("Q4 - Goodness of Fit Tests", {

  cat("Likelihood Ratio Test:\n")

  print(lrt)

  cat("\nHosmer-Lemeshow Test:\n")

  print(hl)

  lrt_p <- lrt[["Pr(>Chi)"]][2]

  cat("\nLRT p-value:", lrt_p, "\n")

  if (lrt_p < 0.05) {

    cat(
      "The fitted model significantly improves",
      "over the null model.\n"
    )

  } else {

    cat(
      "No significant improvement",
      "over the null model.\n"
    )
  }

  cat(
    "\nHosmer-Lemeshow p-value:",
    hl$p.value,
    "\n"
  )

  if (hl$p.value >= 0.05) {

    cat(
      "No significant evidence of poor model fit.\n"
    )

  } else {

    cat(
      "There is significant evidence of poor model fit.\n"
    )
  }
})

# Predict admission probability

probs <- predict(
  logit,
  newdata = admission_test,
  type = "response"
)

pred <- factor(
  ifelse(probs >= 0.5, 1, 0),
  levels = c(0, 1)
)

actual <- factor(
  admission_test$admit,
  levels = c(0, 1)
)

# Confusion matrix

cm <- caret::confusionMatrix(
  pred,
  actual,
  positive = "1",
  mode = "everything"
)

# ROC and AUC

roc_obj <- pROC::roc(
  admission_test$admit,
  probs,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

auc_value <- as.numeric(
  pROC::auc(roc_obj)
)

# Evaluation metrics

logistic_metrics <- c(

  Accuracy =
    unname(cm$overall["Accuracy"]),

  Precision =
    unname(cm$byClass["Precision"]),

  Recall =
    unname(cm$byClass["Recall"]),

  F1_Score =
    unname(cm$byClass["F1"]),

  AUC = auc_value
)

report("Q4 - Confusion Matrix and Model Evaluation", {

  print(cm)

  cat("\nPerformance Metrics:\n")

  print(round(logistic_metrics, 4))

  cat(
    "\nClassification threshold: 0.5\n"
  )
})

# ==========================================================
# Graph 15: ROC curve
# ==========================================================

fpr <- 1 - roc_obj$specificities

tpr <- roc_obj$sensitivities

ord <- order(fpr, tpr)

plot(
  fpr[ord],
  tpr[ord],
  type = "l",
  col = "blue",
  lwd = 1.2,
  xlim = c(0, 1),
  ylim = c(0, 1),
  main = "ROC Curve - Logistic Regression",
  xlab = "False Positive Rate (1 - Specificity)",
  ylab = "True Positive Rate (Sensitivity)"
)

abline(
  0, 1,
  col = "grey70",
  lty = 2
)

legend(
  "bottomright",
  legend = sprintf(
    "AUC = %.4f",
    auc_value
  ),
  bty = "n"
)

# Predict admission for a new student

new_student <- data.frame(

  gre = 650,

  gpa = 3.8,

  rank = factor(
    2,
    levels = levels(admission$rank)
  )
)

new_probability <- predict(
  logit,
  newdata = new_student,
  type = "response"
)

report("Q4 - New Student Admission Prediction", {

  print(new_student)

  cat(
    "\nAdmission Probability:",
    round(new_probability * 100, 2),
    "%\n"
  )
})

# ==========================================================
# Q5. CLASSIFICATION USING KNN, NAIVE BAYES AND DECISION TREE
# DATASET: IRIS
# ==========================================================

cat("\n========== EXPERIMENT 5 ==========\n")

# Training and testing partition

iris_idx <- split_rows(
  iris_data$Species,
  p = 0.7
)

iris_train <- iris_data[iris_idx, ]

iris_test <- iris_data[-iris_idx, ]

# Standardize numerical attributes

preprocess <- caret::preProcess(
  iris_train[, 1:4],
  method = c("center", "scale")
)

train_x <- predict(
  preprocess,
  iris_train[, 1:4]
)

test_x <- predict(
  preprocess,
  iris_test[, 1:4]
)

report("Q5 - Data Preprocessing and Partition", {

  cat("Total Records:", nrow(iris_data), "\n")

  cat("Training Records:", nrow(iris_train), "\n")

  cat("Testing Records:", nrow(iris_test), "\n\n")

  print(head(train_x))

  cat("\nTraining Class Distribution:\n")

  print(table(iris_train$Species))

  cat("\nTesting Class Distribution:\n")

  print(table(iris_test$Species))
})

# ==========================================================
# K-NEAREST NEIGHBORS
# ==========================================================

set.seed(123)

knn_pred <- class::knn(
  train = train_x,
  test = test_x,
  cl = iris_train$Species,
  k = 5
)

# ==========================================================
# NAIVE BAYES
# ==========================================================

nb_model <- e1071::naiveBayes(
  Species ~ .,
  data = iris_train
)

nb_pred <- predict(
  nb_model,
  newdata = iris_test
)

# ==========================================================
# DECISION TREE
# ==========================================================

tree <- rpart::rpart(
  Species ~ .,
  data = iris_train,
  method = "class"
)

tree_pred <- predict(
  tree,
  newdata = iris_test,
  type = "class"
)

# Confusion matrices

knn_cm <- caret::confusionMatrix(
  knn_pred,
  iris_test$Species,
  mode = "everything"
)

nb_cm <- caret::confusionMatrix(
  nb_pred,
  iris_test$Species,
  mode = "everything"
)

tree_cm <- caret::confusionMatrix(
  tree_pred,
  iris_test$Species,
  mode = "everything"
)

report("Q5 - KNN Confusion Matrix", {

  print(knn_cm)
})

report("Q5 - Naive Bayes Model", {

  print(nb_model)
})

report("Q5 - Naive Bayes Confusion Matrix", {

  print(nb_cm)
})

report("Q5 - Decision Tree Confusion Matrix", {

  print(tree_cm)
})

report("Q5 - Decision Tree Model", {

  print(tree)
})

# ==========================================================
# Graph 16: Corrected Decision Tree visualization
# ==========================================================

reset_plot()

par(
  mar = c(2, 2, 4, 2),
  xpd = NA
)

plot(
  tree,
  uniform = TRUE,
  margin = 0.15,
  compress = TRUE
)

title(
  main = "Decision Tree - Iris",
  font.main = 2,
  cex.main = 1.3
)

text(
  tree,
  use.n = TRUE,
  all = FALSE,
  pretty = 0,
  cex = 0.85
)

reset_plot()

# Classification evaluation function

evaluate_classification <- function(cm) {

  a <- cm$byClass[, c(
    "Precision",
    "Recall",
    "F1"
  ), drop = FALSE]

  a[is.na(a)] <- 0

  c(

    Accuracy =
      unname(cm$overall["Accuracy"]),

    Precision =
      mean(a[, "Precision"]),

    Recall =
      mean(a[, "Recall"]),

    F1_Score =
      mean(a[, "F1"])
  )
}

scores <- rbind(

  "k-NN (k=5)" =
    evaluate_classification(knn_cm),

  "Naive Bayes" =
    evaluate_classification(nb_cm),

  "Decision Tree" =
    evaluate_classification(tree_cm)
)

best_model <- rownames(scores)[
  scores[, "Accuracy"] ==
    max(scores[, "Accuracy"])
]

report("Q5 - Classification Performance Comparison", {

  print(round(scores, 4))

  cat(
    "\nBest Models:",
    paste(best_model, collapse = ", "),
    "\n"
  )

  cat(
    "Highest Accuracy:",
    round(max(scores[, "Accuracy"]) * 100, 2),
    "%\n"
  )

  cat(
    "Precision, recall and F1 are macro-averaged.\n"
  )
})

# ==========================================================
# Graph 17: Classification performance comparison
# ==========================================================

barplot(
  t(scores),
  beside = TRUE,
  col = c(
    "steelblue",
    "orange",
    "darkgreen",
    "firebrick"
  ),
  ylim = c(0, 1.16),
  main = "Classification Performance Comparison",
  ylab = "Score",
  legend.text = c(
    "Accuracy",
    "Precision",
    "Recall",
    "F1_Score"
  ),
  args.legend = list(
    x = "topright",
    cex = 0.8
  )
)

# ==========================================================
# KNN ACCURACY VS K VALUES
# FIVE-FOLD CROSS-VALIDATION
# ==========================================================

set.seed(123)

folds <- caret::createFolds(
  iris_train$Species,
  k = 5
)

k_values <- 1:20

accuracy_values <- sapply(

  k_values,

  function(k) {

    fold_accuracy <- sapply(

      folds,

      function(v) {

        fold_train <- iris_train[-v, ]

        fold_test <- iris_train[v, ]

        pp <- caret::preProcess(
          fold_train[, 1:4],
          method = c("center", "scale")
        )

        a <- predict(
          pp,
          fold_train[, 1:4]
        )

        b <- predict(
          pp,
          fold_test[, 1:4]
        )

        prediction <- class::knn(
          train = a,
          test = b,
          cl = fold_train$Species,
          k = k
        )

        mean(
          prediction == fold_test$Species
        )
      }
    )

    mean(fold_accuracy)
  }
)

# Identify all tied best k values

best_k <- k_values[
  abs(
    accuracy_values - max(accuracy_values)
  ) < 1e-10
]

# ==========================================================
# Graph 18: KNN accuracy vs k
# ==========================================================

plot(
  k_values,
  accuracy_values,
  type = "b",
  pch = 19,
  cex = 0.65,
  col = "darkblue",
  main = "k-NN: Accuracy vs k",
  xlab = "k",
  ylab = "Cross-validation Accuracy",
  xaxt = "n"
)

axis(
  1,
  at = seq(5, 20, 5)
)

report("Q5 - KNN Accuracy for Different K Values", {

  print(data.frame(
    K = k_values,
    Accuracy = round(accuracy_values, 4)
  ))

  cat(
    "\nBest K Values:",
    paste(best_k, collapse = ", "),
    "\n"
  )

  cat(
    "Highest Cross-validation Accuracy:",
    round(max(accuracy_values) * 100, 2),
    "%\n"
  )

  cat(
    "Five-fold cross-validation was performed",
    "on training data only.\n"
  )

  cat(
    "Fixed k = 5 was used for the",
    "three-model testing comparison.\n"
  )
})

# ==========================================================
# FINAL EXPERIMENT SUMMARY
# ==========================================================

report("FINAL EXPERIMENT SUMMARY", {

  cat(
    "Q1 - Data Preprocessing and Descriptive Statistics\n"
  )

  cat("Dataset: Titanic\n")

  cat("Status: Completed\n")

  cat("Age outliers:", length(age_outliers), "\n")

  cat("Fare outliers:", length(fare_outliers), "\n\n")

  cat(
    "Q2 - Exploratory Data Analysis and Visualization\n"
  )

  cat("Dataset: Iris\n")

  cat("Status: Completed\n\n")

  cat(
    "Q3 - Simple and Multiple Linear Regression\n"
  )

  cat("Dataset: Ames Housing\n")

  print(round(regression_results, 4))

  cat(
    "Best Regression Model:",
    best_regression,
    "\n\n"
  )

  cat(
    "Q4 - Logistic Regression\n"
  )

  cat("Dataset: UCLA Binary Admission\n")

  print(round(logistic_metrics, 4))

  cat(
    "\nQ5 - Classification Performance Comparison\n"
  )

  print(round(scores, 4))

  cat(
    "\nBest Classification Models:",
    paste(best_model, collapse = ", "),
    "\n"
  )

  cat(
    "Best Validation K Values:",
    paste(best_k, collapse = ", "),
    "\n"
  )

  cat(
    "\nALL FIVE EXPERIMENTS COMPLETED SUCCESSFULLY.\n"
  )
})

# ==========================================================
# SAVE AND CLOSE PDF
# ==========================================================

dev.off(pdf_device)

cat("\n============================================\n")

cat("ALL FIVE EXPERIMENTS COMPLETED SUCCESSFULLY\n")

cat("PDF GENERATED SUCCESSFULLY\n")

cat("PDF LOCATION:\n")

cat(normalizePath(output), "\n")

cat("============================================\n")

# Automatically open PDF on Windows

if (.Platform$OS.type == "windows") {

  shell.exec(normalizePath(output))
}
