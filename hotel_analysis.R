options(stringsAsFactors = FALSE)
graphics.off()

# ---------------- Paths ----------------
message("Choose the Hotel Booking CSV file.")
input_file  <- file.choose()
project_dir <- dirname(input_file)
output_dir  <- file.path(project_dir, "outputs")
plot_dir    <- file.path(output_dir, "plots")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

if (!dir.exists(plot_dir)) {
  output_dir <- file.path(tempdir(), "outputs")
  plot_dir   <- file.path(output_dir, "plots")
  dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
}
cat("Outputs will be saved in:", output_dir, "\n")

# ---------------- Read data ----------------
read_hotel_csv <- function(path) {
  encodings_to_try <- c("UTF-8-BOM", "UTF-8", "")
  for (enc in encodings_to_try) {
    res <- tryCatch(
      read.csv(
        path,
        na.strings = c("", "NULL", "NA", "NaN"),
        stringsAsFactors = FALSE,
        check.names = FALSE,
        fileEncoding = enc
      ),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    if (!is.null(res)) return(res)
  }
  stop("Failed to read CSV file with supported encodings: ", path)
}

hotel <- read_hotel_csv(input_file)
names(hotel) <- trimws(names(hotel))
names(hotel)[1] <- sub("^\ufeff", "", names(hotel)[1])
names(hotel)[1] <- sub("^ï»¿", "", names(hotel)[1])

required_cols <- c("Hotel_Type", "Canceled", "Booking_Lead_Days",
                   "Weekend_Nights", "Weekday_Nights", "Adults",
                   "Children", "Daily_Room_Rate")
missing_cols <- setdiff(required_cols, names(hotel))
if (length(missing_cols) > 0) {
  cat("Column names found in the file:\n")
  print(names(hotel))
  stop("These columns are missing or named differently: ",
       paste(missing_cols, collapse = ", "))
}

cat("Rows before cleaning:", nrow(hotel), "\n")
cat("Columns:", ncol(hotel), "\n")
cat("Column names:\n")
print(names(hotel))
cat("Data types:\n")
print(sapply(hotel, class))
cat("Summary of raw data:\n")
print(summary(hotel))

# ---------------- Cleaning ----------------
rows_before <- nrow(hotel)

duplicate_rows    <- duplicated(hotel)
number_duplicates <- sum(duplicate_rows)
hotel <- hotel[!duplicate_rows, , drop = FALSE]

na_share     <- colMeans(is.na(hotel))
cols_to_drop <- setdiff(names(na_share)[na_share > 0.5], required_cols)
if (length(cols_to_drop) > 0) {
  cat("Dropping columns with more than 50% missing values:",
      paste(cols_to_drop, collapse = ", "), "\n")
  hotel <- hotel[, !(names(hotel) %in% cols_to_drop), drop = FALSE]
}

rows_with_missing    <- !complete.cases(hotel)
rows_removed_missing <- sum(rows_with_missing)
hotel_clean <- hotel[!rows_with_missing, , drop = FALSE]

if (nrow(hotel_clean) == 0) {
  stop("No rows left after removing missing values. Check the data file.")
}

canceled_chr <- trimws(as.character(hotel_clean$Canceled))
hotel_clean$Canceled <- ifelse(
  tolower(canceled_chr) == "yes", 1,
  ifelse(tolower(canceled_chr) == "no", 0,
         suppressWarnings(as.numeric(canceled_chr)))
)

numeric_columns <- c("Booking_Lead_Days", "Weekend_Nights", "Weekday_Nights",
                     "Adults", "Children", "Daily_Room_Rate", "Canceled")
for (col in numeric_columns) {
  hotel_clean[[col]] <- suppressWarnings(as.numeric(as.character(hotel_clean[[col]])))
}

hotel_clean <- hotel_clean[complete.cases(hotel_clean[, required_cols]), , drop = FALSE]
if (nrow(hotel_clean) == 0) {
  stop("No rows left after converting columns to numeric. Check column values.")
}

adr_q   <- quantile(hotel_clean$Daily_Room_Rate, c(0.25, 0.75), na.rm = TRUE)
adr_iqr <- adr_q[2] - adr_q[1]
adr_outliers <- sum(
  hotel_clean$Daily_Room_Rate < adr_q[1] - 1.5 * adr_iqr |
    hotel_clean$Daily_Room_Rate > adr_q[2] + 1.5 * adr_iqr,
  na.rm = TRUE
)

lead_q   <- quantile(hotel_clean$Booking_Lead_Days, c(0.25, 0.75), na.rm = TRUE)
lead_iqr <- lead_q[2] - lead_q[1]
lead_outliers <- sum(
  hotel_clean$Booking_Lead_Days < lead_q[1] - 1.5 * lead_iqr |
    hotel_clean$Booking_Lead_Days > lead_q[2] + 1.5 * lead_iqr,
  na.rm = TRUE
)

cleaning_report <- data.frame(
  measure = c("Rows before cleaning", "Duplicate rows removed",
              "Rows with missing values removed", "Rows after cleaning",
              "Missing cells after cleaning", "ADR outliers inspected",
              "Lead-time outliers inspected"),
  value = c(rows_before, number_duplicates, rows_removed_missing,
            nrow(hotel_clean), sum(is.na(hotel_clean)), adr_outliers, lead_outliers)
)
write.csv(cleaning_report, file.path(output_dir, "cleaning_report.csv"), row.names = FALSE)
write.csv(hotel_clean, file.path(output_dir, "Hotel_Booking_cleaned.csv"), row.names = FALSE)

cat("Rows after cleaning:", nrow(hotel_clean), "\n")
cat("Duplicates removed:", number_duplicates, "\n")
cat("Rows with missing values removed:", rows_removed_missing, "\n")

pal <- c("steelblue", "orange", "darkseagreen3", "tomato2", "plum", "gold")

# ---------------- 1. Bookings and cancellation by hotel type ----------------
png(file.path(plot_dir, "01_hotel_bookings_cancellation.png"), 1000, 700)
par(mfrow = c(1, 2))
hotel_counts <- table(hotel_clean$Hotel_Type)
barplot(hotel_counts, main = "Bookings by Hotel Type",
        xlab = "Hotel type", ylab = "Number of bookings",
        col = pal[seq_along(hotel_counts)])
cancel_rate <- aggregate(Canceled ~ Hotel_Type, data = hotel_clean, FUN = mean)
cancel_rate$Canceled <- cancel_rate$Canceled * 100
barplot(cancel_rate$Canceled, names.arg = cancel_rate$Hotel_Type,
        main = "Cancellation Rate by Hotel Type", xlab = "Hotel type",
        ylab = "Cancellation rate (%)", col = pal[seq_len(nrow(cancel_rate))])
par(mfrow = c(1, 1))
dev.off()

# ---------------- 2. Lead time vs cancellation ----------------
png(file.path(plot_dir, "02_lead_time_cancellation.png"), 1000, 700)
cancel_factor <- factor(hotel_clean$Canceled, levels = c(0, 1),
                        labels = c("Not canceled", "Canceled"))
boxplot(hotel_clean$Booking_Lead_Days ~ cancel_factor,
        main = "Booking Lead Time by Cancellation Status",
        xlab = "Cancellation status", ylab = "Lead time (days)",
        col = c("darkseagreen3", "tomato2"))
dev.off()

# ---------------- 3. Daily room rate by hotel type ----------------
png(file.path(plot_dir, "03_adr_by_hotel.png"), 1000, 700)
boxplot(Daily_Room_Rate ~ Hotel_Type, data = hotel_clean,
        main = "Room Rate by Hotel Type",
        xlab = "Hotel type", ylab = "Average daily rate (ADR)",
        col = pal[seq_along(hotel_counts)], outline = FALSE)
dev.off()

# ---------------- 4. Weekend vs weekday nights ----------------
png(file.path(plot_dir, "04_weekend_weekday_stays.png"), 1000, 700)
plot(hotel_clean$Weekend_Nights, hotel_clean$Weekday_Nights,
     pch = 16, cex = 0.35, col = rgb(0.1, 0.3, 0.7, 0.25),
     main = "Weekend Stays and Weekday Stays",
     xlab = "Weekend nights", ylab = "Week nights")
abline(lm(Weekday_Nights ~ Weekend_Nights, data = hotel_clean),
       col = "red", lwd = 2)
dev.off()

# ---------------- 5. Extreme values ----------------
png(file.path(plot_dir, "05_unusual_values.png"), 1000, 700)
par(mfrow = c(1, 2))
boxplot(hotel_clean$Daily_Room_Rate, main = "ADR Extreme Values",
        ylab = "ADR", col = "gold")
boxplot(hotel_clean$Booking_Lead_Days, main = "Lead Time Extreme Values",
        ylab = "Days", col = "plum")
par(mfrow = c(1, 1))
dev.off()

# ---------------- 6. K-Means clustering ----------------
cluster_cols <- c("Booking_Lead_Days", "Weekend_Nights",
                  "Weekday_Nights", "Daily_Room_Rate", "Children")
cluster_data <- hotel_clean[, cluster_cols, drop = FALSE]

col_sd <- apply(cluster_data, 2, sd, na.rm = TRUE)
cluster_data <- cluster_data[, !is.na(col_sd) & col_sd > 0, drop = FALSE]

if (ncol(cluster_data) >= 2 && nrow(cluster_data) >= 3) {
  cluster_scaled <- scale(cluster_data)
  set.seed(123)

  k  <- min(3, nrow(cluster_scaled) - 1)
  km <- kmeans(cluster_scaled, centers = k, nstart = 25)

  cluster_sizes <- as.data.frame(table(km$cluster))
  names(cluster_sizes) <- c("cluster", "size")

  cluster_centers_original <- as.data.frame(
    sweep(km$centers, 2, attr(cluster_scaled, "scaled:scale"), "*") +
      matrix(attr(cluster_scaled, "scaled:center"),
             nrow = k, ncol = ncol(cluster_scaled), byrow = TRUE)
  )
  cluster_centers_original$cluster <- seq_len(k)

  write.csv(cluster_sizes, file.path(output_dir, "kmeans_cluster_sizes.csv"), row.names = FALSE)
  write.csv(cluster_centers_original, file.path(output_dir, "kmeans_cluster_centers.csv"), row.names = FALSE)

  if (all(c("Booking_Lead_Days", "Daily_Room_Rate") %in% colnames(cluster_scaled))) {
    png(file.path(plot_dir, "06_kmeans_clusters.png"), 1000, 700)
    plot(cluster_scaled[, "Booking_Lead_Days"], cluster_scaled[, "Daily_Room_Rate"],
         col = km$cluster, pch = 16, cex = 0.45,
         main = "K-Means Clusters: Lead Time and ADR",
         xlab = "Scaled lead time", ylab = "Scaled ADR")
    legend("topright", legend = paste("Cluster", seq_len(k)), col = seq_len(k), pch = 16)
    dev.off()
  }
} else {
  message("Skipping K-Means: not enough non-constant numeric columns or rows.")
}

# ---------------- 7. Decision tree ----------------
library(rpart)

model_columns <- c("Canceled", "Hotel_Type", "Booking_Lead_Days",
                   "Weekend_Nights", "Weekday_Nights", "Adults",
                   "Children", "Daily_Room_Rate")
model_data <- hotel_clean[, model_columns, drop = FALSE]
model_data$Canceled <- factor(model_data$Canceled, levels = c(0, 1),
                              labels = c("Not_Canceled", "Canceled"))
model_data$Hotel_Type <- factor(model_data$Hotel_Type)

set.seed(123)
train_index <- sample(seq_len(nrow(model_data)), size = floor(0.70 * nrow(model_data)))
train <- model_data[train_index, , drop = FALSE]
test  <- model_data[-train_index, , drop = FALSE]

tree_model <- rpart(Canceled ~ ., data = train, method = "class",
                    control = rpart.control(cp = 0.001, minsplit = 50, maxdepth = 5))

if (!is.null(tree_model$variable.importance)) {
  imp_df <- data.frame(
    variable = names(tree_model$variable.importance),
    importance = as.numeric(tree_model$variable.importance)
  )
  write.csv(imp_df, file.path(output_dir, "decision_tree_variable_importance.csv"),
            row.names = FALSE)
}

predicted <- predict(tree_model, test, type = "class")
confusion_matrix <- table(Actual = test$Canceled, Predicted = predicted)
accuracy <- mean(predicted == test$Canceled)

write.csv(as.data.frame.matrix(confusion_matrix),
          file.path(output_dir, "decision_tree_confusion_matrix.csv"))
write.csv(data.frame(accuracy = accuracy),
          file.path(output_dir, "decision_tree_accuracy.csv"), row.names = FALSE)

if (nrow(tree_model$frame) > 1) {
  png(file.path(plot_dir, "07_decision_tree.png"), 1400, 900)
  plot(tree_model, uniform = TRUE, margin = 0.1)
  text(tree_model, use.n = TRUE, cex = 0.65)
  dev.off()
} else {
  message("The tree has no splits, so the tree plot was skipped.")
}

cat("\nDecision tree confusion matrix:\n")
print(confusion_matrix)
cat("Decision tree accuracy:", round(accuracy, 4), "\n")
cat("\nProject completed. Outputs are in:", output_dir, "\n")
