library(h2o)

# Initialize H2O
h2o.init()

setwd("D:/PhD work/SEER/Shiny app/RecurrenceOnline/nochemo_h2o_models")
# Define file paths and load files
file_paths <- paste0("D:/PhD work/SEER/H2O/Chemo_0_split", 1:4, ".csv")
alive_datasets <- lapply(file_paths, h2o.importFile)
dead_dataset <- h2o.importFile("D:/PhD work/SEER/H2O/Chemo_1.csv")

# Function to merge alive and dead datasets, and process data
process_data <- function(alive_data, dead_data) {
  # Merge the alive and dead datasets
  merged_data <- h2o.rbind(alive_data, dead_data)
  
  # Define the response column
  response <- "Bad_prognosis"
  
  # Convert the response column to a factor
  merged_data[[response]] <- as.factor(merged_data[[response]])
  
  # Identify the predictor columns by excluding the response column and "PatientID"
  predictors <- setdiff(names(merged_data), c(response, "PatientID"))
  
  # Return a list containing the merged data, predictors, and response column
  return(list(merged_data = merged_data, predictors = predictors, response = response))
}

#alive_datasets is a list of datasets, each containing data about alive patients.
#dead_dataset is a single dataset containing data about dead patients.
#process_data is applied to each element of alive_datasets, merging each with dead_dataset.
processed_data <- lapply(alive_datasets, process_data, dead_data = dead_dataset)

# Set the static random seed for training
static_seed <- 1696240225113
set.seed(static_seed %% .Machine$integer.max)

# Define fold assignment and number of folds
fold_assignment <- "Random"
nfolds <- 5

# Function to train GBM model
train_gbm_model <- function(data, predictors, response) {
  h2o.gbm(
    x = predictors,
    y = response,
    training_frame = data,
    nfolds = nfolds,
    fold_assignment = fold_assignment,
    seed = static_seed,
    ntrees = 100,
    max_depth = 10,
    keep_cross_validation_predictions = TRUE,
    keep_cross_validation_fold_assignment = TRUE,
    keep_cross_validation_models = TRUE
  )
}

models <- mapply(function(data) train_gbm_model(data$merged_data, data$predictors, data$response), processed_data, SIMPLIFY = FALSE)

# Save models
model_paths <- lapply(seq_along(models), function(i) {
  h2o.saveModel(models[[i]], path = getwd(), force = TRUE, filename = paste0("chemo_", i))
})

# Function to extract cross-validation metrics summary
cv_metrics_summary <- function(model) {
  model@model$cross_validation_metrics_summary
}

cv_metrics <- lapply(models, cv_metrics_summary)

# Save cross-validation metrics to CSV
lapply(seq_along(cv_metrics), function(i) write.csv(cv_metrics[[i]], paste0("chemo_metrics", i, ".csv")))

# Function to calculate balanced accuracy from confusion matrix
calculate_balanced_accuracy <- function(cm) {
  TN <- as.numeric(cm[1, "0"])
  FP <- as.numeric(cm[1, "1"])
  FN <- as.numeric(cm[2, "0"])
  TP <- as.numeric(cm[2, "1"])
  
  specificity <- TN / (TN + FP)
  sensitivity <- TP / (TP + FN)
  balanced_accuracy <- (specificity + sensitivity) / 2
  
  balanced_accuracy
}

# Get confusion matrices and calculate balanced accuracy
confusion_matrices <- lapply(models, h2o.confusionMatrix)
balanced_accuracies <- sapply(confusion_matrices, calculate_balanced_accuracy)

# Print balanced accuracies
sapply(seq_along(balanced_accuracies), function(i) cat("Balanced Accuracy for Model", i, ":", balanced_accuracies[i], "\n"))

# Plot ROC curves and calculate AUC
auc_values <- sapply(models, function(model) h2o.auc(model, xval = TRUE))

# Function to get ROC curve data 
roc_data <- function(model, data) {
  perf <- h2o.performance(model, data)
  
  # Print the performance object for diagnostics
  print(perf)
  
  fpr <- perf@metrics$thresholds_and_metric_scores$fpr
  tpr <- perf@metrics$thresholds_and_metric_scores$tpr
  
  list(fpr = fpr, tpr = tpr)
}


# Extract the merged data from processed_data and calculate ROC curves
roc_curves <- lapply(seq_along(models), function(i) {
  roc_data(models[[i]], processed_data[[i]]$merged_data)
})

#plot roc
plot(roc_curves[[1]]$fpr, roc_curves[[1]]$tpr, type = "l", col = "blue", lwd = 2, main = "ROC Curve - Chemo", xlab = "False Positive Rate", ylab = "True Positive Rate")

#show average AUC
avg_auc <- mean(auc_values)
legend("bottomright", legend = paste("Average AUC =", format(avg_auc, digits = 3)), col = "blue", lwd = 2)

# Extract and save cross-validation predictions
cv_preds <- lapply(models, function(model) {
  pred_frame_id <- model@model[["cross_validation_holdout_predictions_frame_id"]][["name"]]
  as.data.frame(h2o.getFrame(pred_frame_id))
})

predictions_with_ids <- mapply(function(processed, preds) {
  # Extracting merged data from processed_data
  data_df <- as.data.frame(processed$merged_data)
  
  # Extracting predictions from preds
  pred <- preds$p1
  
  # Combine PatientID, Bad_prognosis, and predictions
  combined_df <- cbind(data_df$PatientID, data_df$Bad_prognosis, pred)
  
  # Set column names
  colnames(combined_df) <- c("PatientID", "Bad_prognosis", "Prediction")
  
  # Return combined dataframe
  return(combined_df)
}, processed_data, cv_preds, SIMPLIFY = FALSE)


# Save predictions to CSV
lapply(seq_along(predictions_with_ids), function(i) {
  write.csv(predictions_with_ids[[i]], paste0("Chemo_pred_", i, ".csv"), row.names = FALSE)
})

######################No chemo################################
# Define file paths and load files
file_paths <- paste0("D:/PhD work/SEER/H2O/NoChemo_0_split", 1:7, ".csv")
alive_datasets <- lapply(file_paths, h2o.importFile)
dead_dataset <- h2o.importFile("D:/PhD work/SEER/H2O/NoChemo_1.csv")

# Function to merge alive and dead datasets, and process data
process_data <- function(alive_data, dead_data) {
  merged_data <- h2o.rbind(alive_data, dead_data)
  response <- "Bad_prognosis"
  merged_data[[response]] <- as.factor(merged_data[[response]])
  predictors <- setdiff(names(merged_data), c(response, "PatientID"))
  return(list(merged_data = merged_data, predictors = predictors, response = response))
}

processed_data <- lapply(alive_datasets, process_data, dead_data = dead_dataset)

# Set the static random seed for training
static_seed <- 1696240225113
set.seed(static_seed %% .Machine$integer.max)

# Define fold assignment and number of folds
fold_assignment <- "Random"
nfolds <- 5

# Function to train GBM model
train_gbm_model <- function(data, predictors, response) {
  h2o.gbm(
    x = predictors,
    y = response,
    training_frame = data,
    nfolds = nfolds,
    fold_assignment = fold_assignment,
    seed = static_seed,
    ntrees = 100,
    max_depth = 10,
    keep_cross_validation_predictions = TRUE,
    keep_cross_validation_fold_assignment = TRUE,
    keep_cross_validation_models = TRUE
  )
}

models <- mapply(function(data) train_gbm_model(data$merged_data, data$predictors, data$response), processed_data, SIMPLIFY = FALSE)

# Save models as rds
model_paths <- lapply(seq_along(models), function(i) {
  h2o.saveModel(models[[i]], path = getwd(), force = TRUE, filename = paste0("nochemo_", i))
})

# Save models as h2o models
model_paths <- lapply(seq_along(models), function(i) {
  h2o.saveModel(models[[i]], path = getwd(), force = TRUE, filename = paste0("nochemo_", i))
})

# Function to extract cross-validation metrics summary
cv_metrics_summary <- function(model) {
  model@model$cross_validation_metrics_summary
}

cv_metrics <- lapply(models, cv_metrics_summary)

# Save cross-validation metrics to CSV
lapply(seq_along(cv_metrics), function(i) write.csv(cv_metrics[[i]], paste0("metrics_nochemo", i, ".csv")))

# Function to calculate balanced accuracy from confusion matrix
calculate_balanced_accuracy <- function(cm) {
  TN <- as.numeric(cm[1, "0"])
  FP <- as.numeric(cm[1, "1"])
  FN <- as.numeric(cm[2, "0"])
  TP <- as.numeric(cm[2, "1"])
  
  specificity <- TN / (TN + FP)
  sensitivity <- TP / (TP + FN)
  balanced_accuracy <- (specificity + sensitivity) / 2
  
  balanced_accuracy
}

# Get confusion matrices and calculate balanced accuracy
confusion_matrices <- lapply(models, h2o.confusionMatrix)
balanced_accuracies <- sapply(confusion_matrices, calculate_balanced_accuracy)

# Print balanced accuracies
sapply(seq_along(balanced_accuracies), function(i) cat("Balanced Accuracy for Model", i, ":", balanced_accuracies[i], "\n"))

# Function to get ROC curve data 
roc_data <- function(model, data) {
  perf <- h2o.performance(model, data)
  
  # Print the performance object for diagnostics
  print(perf)
  
  fpr <- perf@metrics$thresholds_and_metric_scores$fpr
  tpr <- perf@metrics$thresholds_and_metric_scores$tpr
  
  list(fpr = fpr, tpr = tpr)
}


# Extract the merged data from processed_data and calculate ROC curves
roc_curves <- lapply(seq_along(models), function(i) {
  roc_data(models[[i]], processed_data[[i]]$merged_data)
})

#plot roc
plot(roc_curves[[1]]$fpr, roc_curves[[1]]$tpr, type = "l", col = "blue", lwd = 2, main = "ROC Curve - No Chemo", xlab = "False Positive Rate", ylab = "True Positive Rate")

#show average AUC
avg_auc <- mean(auc_values)
legend("bottomright", legend = paste("Average AUC =", format(avg_auc, digits = 3)), col = "blue", lwd = 2)

# Extract and save cross-validation predictions
cv_preds <- lapply(models, function(model) {
  pred_frame_id <- model@model[["cross_validation_holdout_predictions_frame_id"]][["name"]]
  as.data.frame(h2o.getFrame(pred_frame_id))
})

# Extract and save cross-validation predictions
cv_preds <- lapply(models, function(model) as.data.frame(h2o.getFrame(model@model[["cross_validation_holdout_predictions_frame_id"]][["name"]])))

# Combine predictions with Patient ID and Bad_prognosis
predictions_with_ids <- mapply(function(data, preds) {
  data_df <- as.data.frame(data$merged_data)
  cbind(data_df$PatientID, data_df$Bad_prognosis, cv_preds$p1)
}, processed_data, cv_preds, SIMPLIFY = FALSE)

# Save predictions to CSV
lapply(seq_along(predictions_with_ids), function(i) write.csv(predictions_with_ids[[i]], paste0("NoChemo_pred_", i, ".csv")))

##########################################
#save chemo models as h2o frame
chemo1 <- readRDS("chemo_1.rds")
chemo1 <-as.data.frame(chemo1)
h2o_frame_chemo1 <- as.h2o(chemo1)

chemo1 <- h2o.loadModel("D:/PhD work/SEER/Shiny app/RecurrenceOnline/chemo1.rds")
h2o.load