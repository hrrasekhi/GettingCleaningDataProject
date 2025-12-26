## run_analysis.R
## Getting and Cleaning Data Course Project - UCI HAR Dataset
## Produces: tidy_data.txt (averages by subject & activity)

suppressPackageStartupMessages({
  library(dplyr)
})

download_and_unzip <- function(url, dest_zip = "UCI_HAR_Dataset.zip", dest_dir = ".") {
  if (!file.exists(dest_zip)) {
    download.file(url, dest_zip, method = "auto", quiet = TRUE)
  }
  if (!dir.exists(file.path(dest_dir, "UCI HAR Dataset"))) {
    unzip(dest_zip, exdir = dest_dir)
  }
}

load_set <- function(base_path, set_name) {
  # set_name: "train" or "test"
  x_path <- file.path(base_path, set_name, paste0("X_", set_name, ".txt"))
  y_path <- file.path(base_path, set_name, paste0("y_", set_name, ".txt"))
  s_path <- file.path(base_path, set_name, paste0("subject_", set_name, ".txt"))
  
  X <- read.table(x_path)
  y <- read.table(y_path, col.names = "activity_id")
  subject <- read.table(s_path, col.names = "subject")
  
  bind_cols(subject, y, X)
}

# ----------------------------
# 0) Get data
# ----------------------------
data_url <- "https://d396qusza40orc.cloudfront.net/getdata%2Fprojectfiles%2FUCI%20HAR%20Dataset.zip"
download_and_unzip(data_url)

base_path <- file.path("UCI HAR Dataset")

# ----------------------------
# 1) Merge train + test
# ----------------------------
features <- read.table(file.path(base_path, "features.txt"), col.names = c("index", "feature"))
activity_labels <- read.table(file.path(base_path, "activity_labels.txt"),
                              col.names = c("activity_id", "activity"))

train <- load_set(base_path, "train")
test  <- load_set(base_path, "test")

full <- bind_rows(train, test)

# add feature names to columns 3..(ncol)
colnames(full)[3:ncol(full)] <- features$feature

# ----------------------------
# 2) Extract only mean() and std()
# ----------------------------
# Keep subject, activity_id, and features with mean() or std()
mean_std_cols <- grepl("mean\\(\\)|std\\(\\)", features$feature)
keep_names <- c("subject", "activity_id", features$feature[mean_std_cols])

data_ms <- full %>% select(all_of(keep_names))

# ----------------------------
# 3) Use descriptive activity names
# ----------------------------
data_ms <- data_ms %>%
  left_join(activity_labels, by = "activity_id") %>%
  select(subject, activity, everything(), -activity_id)

# ----------------------------
# 4) Descriptive variable names
# ----------------------------
# Clean variable names (make them readable + consistent)
clean_names <- names(data_ms)

clean_names <- gsub("^t", "Time", clean_names)
clean_names <- gsub("^f", "Frequency", clean_names)
clean_names <- gsub("Acc", "Accelerometer", clean_names)
clean_names <- gsub("Gyro", "Gyroscope", clean_names)
clean_names <- gsub("Mag", "Magnitude", clean_names)
clean_names <- gsub("BodyBody", "Body", clean_names)
clean_names <- gsub("\\()", "", clean_names)
clean_names <- gsub("-", "_", clean_names)
clean_names <- gsub(",", "_", clean_names)

names(data_ms) <- clean_names

# ----------------------------
# 5) Independent tidy dataset: mean of each variable by subject & activity
# ----------------------------
tidy <- data_ms %>%
  group_by(subject, activity) %>%
  summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

# Write output
write.table(tidy, file = "tidy_data.txt", row.names = FALSE)

message("Done. Output written to tidy_data.txt")
