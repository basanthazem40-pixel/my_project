# Hotel Booking Cancellation Analysis (R)

An R analysis of hotel booking data: cleaning, exploratory charts, clustering, and a
decision-tree model that predicts whether a booking will be cancelled.

Built as a data-analysis project for my Computer Science and Data Science degree at
Alexandria University.

## What the script does

**1. Reading and validation**
- Asks for the booking CSV, then tries several encodings (UTF-8-BOM, UTF-8, system default)
  so the file loads even when it was exported from Excel.
- Strips byte-order marks and whitespace from column names.
- Checks that every required column exists and stops with a readable message if one is missing.

**2. Cleaning**
- Removes duplicate rows.
- Drops columns that are more than 50% missing (never the required ones).
- Removes rows with missing values in the required columns.
- Converts `Canceled` from text (Yes/No) to 0/1 and coerces the numeric columns.
- Inspects outliers in `Daily_Room_Rate` and `Booking_Lead_Days` using the 1.5 x IQR rule
  and reports how many it found.
- Writes `cleaning_report.csv` so every cleaning step is auditable, plus the cleaned dataset.

**3. Analysis and charts**
- Bookings and cancellation rates by hotel type.
- Booking lead time and its relationship with cancellation.
- Weekend vs weekday nights, and a regression line between them.
- Guest composition (adults and children).

**4. Clustering**
- k-means over the numeric booking features, with cluster sizes reported.

**5. Prediction**
- A decision tree (`rpart`) trained to predict `Canceled`.
- Evaluated on a held-out test set with a confusion matrix and an accuracy figure.

## Required columns

`Hotel_Type`, `Canceled`, `Booking_Lead_Days`, `Weekend_Nights`, `Weekday_Nights`,
`Adults`, `Children`, `Daily_Room_Rate`

## Requirements

- R (tested with base R)
- The `rpart` package: `install.packages("rpart")`

## How to run

1. Open `hotel_analysis.R` in RStudio.
2. Run the whole script. A file picker appears: choose the booking CSV.
3. An `outputs/` folder is created next to the CSV, containing:
   - `cleaning_report.csv` - the cleaning audit
   - `Hotel_Booking_cleaned.csv` - the cleaned dataset
   - `plots/` - every chart as a PNG

If the folder is not writable, the script falls back to a temporary directory and prints
where the outputs went.

## Author

Basant Hazem - Computer Science and Data Science student, Alexandria University
