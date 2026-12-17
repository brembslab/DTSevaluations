install.packages(c("randomForest", "dplyr", "caret", "shiny", "plotly"))
library(data.table)
library(randomForest)

pause_annotations <- readRDS("annotation_files/pause_annotations.rds")

trainingdata <- list()

test_vec <- seq(1, 178, by = 1) #Creates a vector, numbering the trainingdata flies. To use for different stuff change 1 to the number of the first file in y'alls dataset, 178 to the last.


# Import training data for the model to learn from
for(x in seq_along(test_vec)) {
  
  file_number <- test_vec[x]
  
  trainingdata[[x]] <- flyDataImport(
    paste0(
      "/media/fridik/Data 1/Project/DTSevaluations/trainingdata/pause_detection/test-", #If'n y'all want to use this for y'alls own data, ya best change this'n to you's own folder
      file_number,
      ".xml"
    )
  )
}

# Store features from each annotated recording
feature_list <- list()

for (i in seq_along(trainingdata)) {
  
  # Skip recordings without annotations
  if (i > length(pause_annotations) ||
      is.null(pause_annotations[[i]]) ||
      nrow(pause_annotations[[i]]) == 0) {
    next
  }
  
  # Extract raw data and annotations
  rawdata <- trainingdata[[i]]$rawdata
  annotations <- pause_annotations[[i]]
  
  # Extract features
  features <- extract_pause_features(
    rawdata,
    annotations
  )
  
  # Keep track of the source recording
  features$recording <- i
  
  # Store the result
  feature_list[[as.character(i)]] <- features
}

# Combine all recordings
training_features <- do.call(rbind, feature_list)

# Check the results
dim(training_features)
table(training_features$pause)
length(unique(training_features$recording))

set.seed(123)

# Identify the available recordings
recording_ids <- unique(training_features$recording)

# Randomly select 20% of recordings for validation
validation_ids <- sample(
  recording_ids,
  size = ceiling(0.2 * length(recording_ids))
)

# Split the data by recording
train_data <- training_features[
  !training_features$recording %in% validation_ids,
]

validation_data <- training_features[
  training_features$recording %in% validation_ids,
]

# Check the split
length(unique(train_data$recording))
length(unique(validation_data$recording))

table(train_data$pause)
table(validation_data$pause)

library(randomForest)

set.seed(123)

#Trains random forest model
rf_model <- randomForest(
  pause ~ variance +
    sd +
    mean_abs_velocity +
    max_abs_velocity +
    mean_abs_acceleration,
  data = train_data,
  ntree = 500,
  importance = TRUE,
  classwt = c("flight" = 1, "pause" = 5)
)

#Saves the model to a file, along with the metadata

model_info <- list(
  model = rf_model,
  features = c(
    "variance",
    "sd",
    "mean_abs_velocity",
    "max_abs_velocity",
    "mean_abs_acceleration"
  ),
  window_size = 21,
  sampling_interval_ms = 50,
  pause_threshold = 0.8,
  model_type = "Random Forest",
  number_of_trees = 500
)

saveRDS(
  model_info,
  "pause_detection_model.rds"  #Y'all can change this to what your model's called
)

print(rf_model)

# Predict the held-out recordings
predictions <- predict(
  rf_model,
  newdata = validation_data
)

# Compare predictions with manual labels
confusion_matrix <- table(
  Actual = validation_data$pause,
  Predicted = predictions
)

confusion_matrix

# Extract confusion-matrix values
TP <- confusion_matrix["pause", "pause"]
FN <- confusion_matrix["pause", "flight"]
FP <- confusion_matrix["flight", "pause"]
TN <- confusion_matrix["flight", "flight"]

# Performance metrics
precision <- TP / (TP + FP)
recall <- TP / (TP + FN)
F1 <- 2 * precision * recall / (precision + recall)
accuracy <- (TP + TN) / sum(confusion_matrix)

data.frame(
  Accuracy = accuracy,
  Precision = precision,
  Recall = recall,
  F1 = F1
)