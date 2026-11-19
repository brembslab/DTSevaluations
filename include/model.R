library(data.table)
library(randomForest)

pause_annotations <- readRDS("pause_annotations.rds")

trainingdata <- list()
testingdata <- list()

wtb_vec <- seq(0, 43, by = 1) #Creates a vector, numbering the wtb flies, to be used as training data
rut_vec <- seq(0, 26, by = 1) #Creates a vector, numbering the rut flies, to be used as testing data

# Generate training data from the wtb flies
for(x in seq_along(wtb_vec)) {
  
  file_number <- wtb_vec[x]
  
  trainingdata[[x]] <- flyDataImport(
    paste0(
      "/media/fridik/Data 1/Project/DTSevaluations/example_data/Self-learning/wtb-",
      file_number,
      ".xml"
    )
  )
}

# Generate testing data from the rut flies
for(i in seq_along(rut_vec)) {
  
  file_number <- rut_vec[i]
  
  testingdata[[i]] <- flyDataImport(
    paste0(
      "/media/fridik/Data 1/Project/DTSevaluations/example_data/Self-learning/rut-",
      file_number,
      ".xml"
    )
  )
}

extract_pause_features <- function(rawdata, annotations = NULL,
                                   span = 21,
                                   pause_fraction = 0.8) {
  
  position <- rawdata$fly
  time <- rawdata$time
  
  velocity <- c(NA, diff(position))
  acceleration <- c(NA, diff(velocity))
  
  features <- data.frame(
    time = time,
    variance = data.table::frollvar(
      position, n = span, align = "center", fill = NA
    ),
    sd = sqrt(data.table::frollvar(
      position, n = span, align = "center", fill = NA
    )),
    mean_abs_velocity = data.table::frollmean(
      abs(velocity), n = span, align = "center", fill = NA
    ),
    max_abs_velocity = data.table::frollapply(
      abs(velocity), n = span, FUN = max,
      align = "center", fill = NA, na.rm = TRUE
    ),
    mean_abs_acceleration = data.table::frollmean(
      abs(acceleration), n = span, align = "center", fill = NA
    )
  )
  
  # Only generate labels when annotations are supplied
  if (!is.null(annotations)) {
    
    is_pause <- rep(FALSE, length(time))
    
    if (nrow(annotations) > 0) {
      for (i in seq_len(nrow(annotations))) {
        is_pause <- is_pause |
          (time >= annotations$start[i] &
             time <= annotations$end[i])
      }
    }
    
    pause_fraction_vec <- data.table::frollmean(
      as.numeric(is_pause),
      n = span,
      align = "center",
      fill = NA
    )
    
    features$pause <- ifelse(
      pause_fraction_vec >= pause_fraction,
      "pause",
      "flight"
    )
    
    features$pause <- factor(
      features$pause,
      levels = c("flight", "pause")
    )
  }
  
  features <- features[complete.cases(features), ]
  
  return(features)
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

#Saves the model to a file 

saveRDS(rf_model, "pause_detection_random_forest.rds")

#Saves the model metadata to file 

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
  "pause_detection_model.rds"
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


########This needs to be moved to the functions part (also the extract_features function)########


#Function to call model and return results: 

detect_pauses <- function(rawdata,
                          model_file = "pause_detection_model.rds",
                          threshold = 0.5,
                          span = 21) {
  
  # Load the trained model
  model_info <- readRDS(model_file)
  
  # Support both a model_info list and a directly saved RF model
  if (is.list(model_info) && !is.null(model_info$model)) {
    rf_model <- model_info$model
  } else {
    rf_model <- model_info
  }
  
  # Extract features
  features <- extract_pause_features(
    rawdata,
    annotations = NULL,
    span = span
  )
  
  # Predict pause probabilities
  pause_prob <- predict(
    rf_model,
    newdata = features,
    type = "prob"
  )[, "pause"]
  
  # Classify windows
  is_pause <- pause_prob >= threshold
  
  # Get recording sampling interval
  dt <- median(diff(rawdata$time), na.rm = TRUE)
  
  if (!is.finite(dt) || dt <= 0) {
    stop("Could not determine a valid sampling interval.")
  }
  
  # Identify continuous pause intervals
  runs <- rle(is_pause)
  
  run_ends <- cumsum(runs$lengths)
  run_starts <- run_ends - runs$lengths + 1
  
  pause_runs <- which(runs$values)
  
  # Convert runs into start/end times
  if (length(pause_runs) > 0) {
    
    pauses <- data.frame(
      start = features$time[run_starts[pause_runs]] - dt / 2,
      end = features$time[run_ends[pause_runs]] + dt / 2
    )
    
    # Keep intervals within recording boundaries
    pauses$start <- pmax(pauses$start, min(rawdata$time))
    pauses$end <- pmin(pauses$end, max(rawdata$time))
    
  } else {
    
    pauses <- data.frame(
      start = numeric(),
      end = numeric()
    )
  }
  
  # Calculate number of pauses
  number_pauses <- nrow(pauses)
  
  # Calculate total pause duration
  pause_duration <- sum(
    pauses$end - pauses$start
  )
  
  # Calculate percentage of recording spent in pauses
  recording_duration <- max(rawdata$time) - min(rawdata$time)
  
  percentage_pause <- if (recording_duration > 0) {
    100 * pause_duration / recording_duration
  } else {
    NA_real_
  }
  
  # Prepare plotting data
  plot_data <- data.frame(
    time = rawdata$time,
    fly = rawdata$fly
  )
  
  # Generate plot
  # Convert raw data to xts
  plot_data <- xts::xts(
    as.numeric(rawdata$fly),
    order.by = as.POSIXct(
      rawdata$time / 1000,
      origin = "1970-01-01",
      tz = "UTC"
    )
  )
  
  colnames(plot_data) <- "Fly position"
  
  # Create interactive dygraph
  p <- dygraphs::dygraph(
    plot_data,
    main = "Detected flight pauses"
  ) %>%
    dygraphs::dyAxis(
      "x",
      label = "Time (ms)",
      valueFormatter = htmlwidgets::JS(
        "function(ms) { return Math.round(ms); }"
      ),
      axisLabelFormatter = htmlwidgets::JS(
        "function(d) { return d.getTime(); }"
      )
    ) %>%
    dygraphs::dyAxis(
      "y",
      label = "Fly position (arbitrary units)"
    )
  
  # Add red shading for detected pauses
  if (nrow(pauses) > 0) {
    for (i in seq_len(nrow(pauses))) {
      p <- p %>%
        dygraphs::dyShading(
          from = as.POSIXct(
            pauses$start[i] / 1000,
            origin = "1970-01-01",
            tz = "UTC"
          ),
          to = as.POSIXct(
            pauses$end[i] / 1000,
            origin = "1970-01-01",
            tz = "UTC"
          ),
          color = "#B22222"
        )
    }
  }
  
  # Return results
  return(list(
    plot = p,
    number_pauses = number_pauses,
    percentage_pause = percentage_pause,
    pause_intervals = pauses
  ))
}