#install.packages("themis")
#install.packages("fastDummies")
#install.packages("heatmaply")
#install.packages("FactoMineR")
#install.packages("factoextra")
options(device = "RStudioGD")
library(dplyr)
library(stringr)
library(ggplot2)
library(rsample)
library(tidymodels)
library(themis)
library(rpart)
library(rpart.plot)
library(forcats) # For sorting bars by count
library(vip)
library(corrplot)
library(fastDummies)
library(heatmaply)
library(caret)
library(kknn)
library(FactoMineR)
library(factoextra)

# https://www.fema.gov/openfema-data-page/disaster-declarations-summaries-v2
disasterSummary = read.csv("DisasterDeclarationsSummaries.csv")
# https://www.fema.gov/openfema-data-page/declaration-denials-v1
disasterDenials = read.csv("DeclarationDenials.csv")

# Don't see any meaningful missing values but see 59 different states?
# AS (American Samoa)
# GU (Guam)
# MP (Northern Marina Islands)
# PR (Puerto Rico)
# VI (US Virgin Islands)
# DC (District of Columbia)
# FM (Federated states of Micronesia)
# MH (Marshall Islands)
# PW (Palau)
summary(disasterSummary)
colSums(is.na(disasterSummary))
colSums(disasterSummary == "")
summaryVars = dim(disasterSummary)
# Again no meaningful missing values. However the denials don't contain
# Fire Management (FM) declaration types so will probably need to remove that
# from the disaster Summary
summary(disasterDenials)
colSums(is.na(disasterDenials))
colSums(disasterDenials == "")
denialVars = dim(disasterDenials)

# Removing Fire Management from disaster summary
#disasterSummary = disasterSummary %>% filter(!(declarationType == "FM"))
# Interestingly the above causes model to perform slightly worse in accuracy/
# ROC AUC/brier score

# Add predictor class to dataframes
disasterDenials$Denied = 1
disasterSummary$Denied = 0

# Remove/update fields (Still to do, need to add Predictor variable to each df)
# Need to remove disasters that show up in both databases (same incidentID) as 
# this indicates a partial denial. Partial denial means the requested program
# for the disaster was not fully met (If requested both ih and pa and only got pa)
denialsNoDate = disasterDenials[, !grepl("Date",names(disasterDenials))]
summaryNoDate = disasterSummary[, !grepl("Date",names(disasterSummary))]

# Should we convert the date into just a year and add as a variable?
# Prob should do some correlation plots
# Might need to show partial denial count plot before removing to get a sense
# of how often that happens

# Replace denials state field with abbreviation to match summary
denialsNoDate$state = denialsNoDate$stateAbbreviation
denialsNoDate$stateAbbreviation = NULL

denialsNoDate$id = NULL # Weird looking id
summaryNoDate$id = NULL
denialsNoDate$declarationRequestNumber = NULL # These aren't the same between the dbs, use incidentID
summaryNoDate$declarationRequestNumber = NULL
denialsNoDate$currentRequestStatus = NULL
summaryNoDate$femaDeclarationString = NULL # Concatenation of declarationType, disasterNumber and state
summaryNoDate$disasterNumber = NULL # Number identifier from the 1950's
summaryNoDate$fyDeclared = NULL # Fiscal year for declaration
summaryNoDate$declarationTitle = NULL # Ex: Name of hurricane
denialsNoDate$incidentName = NULL # Descriptive version of declarationTitle above
summaryNoDate$fipsCountyCode = NULL # Don't have counties within denials csv
summaryNoDate$fipsStateCode = NULL # Already have state field
summaryNoDate$placeCode = NULL # Another version of the county code
summaryNoDate$lastRefresh = NULL
summaryNoDate$hash = NULL
summaryNoDate$designatedIncidentTypes = NULL # Info not found in denials csv. Contains more specific identifiers for a disaster
summaryNoDate$designatedArea = NULL # Info not found in denials csv, denotes county

# Summary declarationType:
# DR = Major Disaster
# FM = Fire Management
# EM = Emergency
# Need to convert denials declarationRequestType to two character code above
replacements = c("Major Disaster" = "DR", "Fire Management" = "FM", "Emergency" = "EM")
denialsNoDate$declarationType = str_replace_all(denialsNoDate$declarationRequestType,replacements)
denialsNoDate$declarationRequestType = NULL

# Rename requestedIncidentTypes to match summary csv
denialsNoDate$incidentType = denialsNoDate$requestedIncidentTypes
denialsNoDate$requestedIncidentTypes = NULL

# Rename program fields to match
summaryNoDate = summaryNoDate %>% rename_with(~str_replace(.,'Declared', ''))
denialsNoDate = denialsNoDate %>% rename_with(~str_replace(.,'Requested', ''))

# Filtering out partial denials
denialsNoDateNoPartial = denialsNoDate[!(denialsNoDate$incidentId %in% summaryNoDate$incidentId),]
summaryNoDateNoPartial = summaryNoDate[!(summaryNoDate$incidentId %in% denialsNoDate$incidentId),]

# Need to combine as the declarationRequestNumber for denials doesn't appear in
# the summary
combined = bind_rows(summaryNoDateNoPartial,denialsNoDateNoPartial)
combined$Denied = factor(combined$Denied)
summary(combined)

# Will need to do resampling techniques due to the denied predictor class being 
# the minority. Can either use upsampling on the denials df or downsample the
# summary df

# Need to remove duplicates as the original disaster summary countains counties
# and different counties got different aid packages
# Apparently have multi-state incidents in the csv, along with states declaring 
# multiple emergencies. Will need to group by incidentId, state and type.
# Actually indian reservations will also request aid too and not always follow
# the same incidentType
combined_squashed = combined %>% group_by(incidentId, state, declarationType, incidentType, tribalRequest) %>%
  summarise(
    state = unique(state),
    declarationType = unique(declarationType),
    incidentType = unique(incidentType),
    ihProgram = max(ihProgram),
    iaProgram = max(iaProgram),
    paProgram = max(paProgram),
    hmProgram = max(hmProgram),
    tribalRequest = max(tribalRequest),
    incidentId = unique(incidentId),
    region = unique(region),
    Denied = unique(Denied)
  )

# Temporarily one-hot encode the state/declarationType/incidentType to do correlation
combined_squashed_encoded = dummy_cols(as.data.frame(combined_squashed), select_columns = c("incidentType","state","declarationType"), remove_selected_columns = TRUE)
combined_squashed_encoded$Denied = as.numeric(combined_squashed_encoded$Denied)
# Cool little map you can zoom in around to see correlations
heatmaply_cor(
  cor(combined_squashed_encoded, use = "pairwise.complete.obs"),
  showticklabels = c(FALSE, FALSE), # Hides clutter until you zoom/hover
  k_col = 5,                        # Highlights 5 main variable clusters
  k_row = 5
)
dev.off()
# Smaller map not showing one-hot-encoded variables
tempcor = combined_squashed
tempcor$Denied = as.numeric(tempcor$Denied)
cormat = cor(tempcor[,sapply(tempcor,is.numeric)],use="complete.obs")
# 2. Plot
print(corrplot(
  cormat,
  method = "circle",      # Options: "circle", "square", "number", "color", "pie"
  type = "upper",         # Show only upper triangle ("full", "upper", "lower")
  order = "hclust",       # Reorder variables by hierarchical clustering
  tl.col = "black",       # Text label color
  tl.srt = 45,            # Rotate top labels 45 degrees
  addCoef.col = "black",  # Display correlation numbers
  number.cex = 0.7        # Size of correlation numbers
))

summary(combined_squashed)

# See some instances where no program was requested (all zeros) and subsequently
# the request was denied
deniedCountByState = table(combined_squashed$Denied,combined_squashed$state)
denied = as.data.frame(deniedCountByState[1,])
accepted = as.data.frame(deniedCountByState[2,])

print(ggplot(denied,aes(x=rownames(denied),y=`deniedCountByState[1, ]`)) + geom_point() +
        labs(title = "Denial Count By State") + xlab("State") + ylab("Count") + 
        theme(axis.text.x = element_text(angle = 45, hjust = 1)))

print(ggplot(accepted,aes(x=rownames(accepted),y=`deniedCountByState[2, ]`)) + geom_point() +
        labs(title = "Accepted Count By State") + xlab("State") + ylab("Count") + 
        theme(axis.text.x = element_text(angle = 45, hjust = 1)))

# Denial Count
print(ggplot(combined_squashed,aes(x=Denied)) + geom_histogram(stat = "count") + 
        labs(title = "Denial Count") + xlab("Denied") + ylab("Count"))

# Disaster count by state
print(ggplot(combined_squashed,aes(x=state)) + geom_histogram(stat = "count") + 
        labs(title = "Count of Disaster Submissions by State") + xlab("State") + ylab("Count") + 
        theme(axis.text.x = element_text(angle = 45, hjust = 1)))

# Count of disaster declaration type
print(ggplot(combined_squashed,aes(x=declarationType)) + geom_histogram(stat = "count") + 
        labs(title = "Count of Disaster Declaration Type") + xlab("Declaration Type") + ylab("Count"))

# Count of disaster incident type
print(ggplot(combined_squashed,aes(x=incidentType)) + geom_histogram(stat = "count") + 
        labs(title = "Count of Disaster Incident Type") + xlab("Incident Type") + ylab("Count") + 
        theme(axis.text.x = element_text(angle = 45, hjust = 1)))

# Count of programs submitted
tempdf = combined_squashed[c("ihProgram","iaProgram","paProgram","hmProgram")]
temptemp = tempdf %>%
  summarise(across(everything(),sum)) %>%
  pivot_longer(cols = everything())

print(ggplot(temptemp,aes(x=name,y=value,fill=name)) + 
        geom_col() + 
        coord_flip() + 
        labs(title = "Count of Program Type") + xlab("Count") + ylab("Program Type") + 
        theme(axis.text.x = element_text(angle = 45, hjust = 1)))

# Have a lot more of some disaster/incident types than others along with program
# types. Will have to standardize values

# To Do
# Split data into test and training
# Standardize the training set after so no data leakage
# Upsample the training set due to minority positive predictor

# Removing incidentId from feature list
final_df = as.data.frame(combined_squashed) %>% select(-incidentId)
final_df$region = factor(final_df$region) # Need to convert this to factor

# Quick Factor Analysis of Mixed Data (FAMD)
res_FAMD = FAMD(final_df,graph=FALSE,ncp=100) # Factor Analysis of Mixed Data (FAMD) method that handles mixed data sets (numeric and categorical)
var_info <- get_famd_var(res_FAMD)
#print(var_info$cos2)    # Quality of representation
#print(var_info$contrib) # Percentage contribution to dimensions
get_eigenvalue(res_FAMD)
# End up with 100 variables but FAMD would only remove 15 variables to get to 95%
# of the variance. Not sure that's worth doing

# Splitting data into test and training
set.seed(123)
split = initial_split(final_df, prop = 0.8, strata = Denied)
train_df = training(split)
test_df = testing(split)

## Building workflow

#https://www.tidymodels.org/start/recipes/
# Outcome is left side of ~, predictors are right side of ~. Would add "update_role" if there were ID only columns
# Use step_dummy to convert the categorical/nominal features into numeric
# Don't have any missing values so don't need to do step_impute
# Need predictor to be factor for step_upsample

#train_df$Denied = factor(train_df$Denied)

rec = recipe(Denied ~ ., data = train_df) %>%
  #step_upsample(Denied, over_ratio = 1) %>%  # over_ratio = 1 balances classes 1:1. Can also try without upsample to see how good predictions are. Update, do have 8 less false positives and overall 5 less incorrect predictions without upsampling
  step_novel(incidentType,state) %>%   # Have novel incidentTypes within the data (When a model encounters a category in your test or production data that was never seen during training)
  step_dummy(all_nominal_predictors()) %>%   # Encodes the categorical variables
  step_center(all_predictors()) %>%          # Center data (subtract mean)
  step_scale(all_predictors())               # Scale data (divide by standard deviation)

# Create CV folds on raw training data, splits training data into 5 folds, might have to modify as not many high performers
cv_folds = vfold_cv(train_df,v=5)

#################### Decision Tree Model ####################
# Pick things to tune and what model to use
dTree_spec <- decision_tree(cost_complexity = tune(), tree_depth = tune(), min_n = tune()) %>%
  set_engine("rpart") %>%
  set_mode("classification")

# Add recipe and tuning to workflow
dT_workflow = workflow() %>%
  add_recipe(rec) %>%
  add_model(dTree_spec)

# Make grid search tuning, setting tree_depth makes it more accurate but reduces readability prob overfits
dT_grid = grid_regular(cost_complexity(),tree_depth(range = c(1,7)),min_n(),levels = 5)

# Set metrics to tune on
dT_metrics = metric_set(accuracy, roc_auc)

# Tune grid
dT_tuned_results = tune_grid(
  object = dT_workflow,
  resamples = cv_folds,
  grid = dT_grid,
  control = control_grid(save_pred = TRUE),
  metrics = dT_metrics
)

# Show grid metrics
autoplot(dT_tuned_results)
show_best(dT_tuned_results, metric = "roc_auc")
dT_best_params = select_best(dT_tuned_results,metric = "roc_auc")
# Final workflow with best params
dT_final_wf = finalize_workflow(dT_workflow,dT_best_params)

# Fit workflow to training data and predict test data
dT_final_fit = last_fit(dT_final_wf, split = split)

# Evaluating final model
collect_metrics(dT_final_fit)

# Generate predictions
preds_tree = collect_predictions(dT_final_fit)# %>%
#conf_mat(truth = Performance, estimate = .pred_class)

tree_engine = extract_fit_engine(dT_final_fit)
rpart.plot(tree_engine, box.palette = "auto", nn = TRUE, roundint = FALSE, fallen.leaves=FALSE)

# See paProgram submission is the most important variable and this was also seen in the correlation heat map
dT_final_fit %>% extract_fit_parsnip() %>% vip() + labs(title = "Decision Tree Variable Importance")

# Confusion matrix for decision tree
cm_tree <- confusionMatrix(preds_tree$.pred_class, preds_tree$Denied, positive = "1")
cat("Decision Tree Confusion Matrix:", "\n") +
  print(cm_tree$table)

# Decision Tree Evaluation Metrics
accuracy_dt = cm_tree$overall["Accuracy"]
sensitivity_dt = cm_tree$byClass["Sensitivity"]
specificity_dt = cm_tree$byClass["Specificity"]

cat("Decision Tree Accuracy:", accuracy_dt, "\n")
cat("Decision Tree Sensitivity:", sensitivity_dt, "\n")
cat("Decision Tree Specificity:", specificity_dt, "\n")

# Need to look at the correlation between the incident type and the program submitted


#################### Random Forest Model ####################

rf_spec = rand_forest(
  trees = tune(),
  mtry = tune(),
  min_n = tune()
) %>% set_engine("ranger",importance = "permutation") %>% # Tells rand_forest to also calculate/store feature/variable importance metrics to be passed into vip() later
  set_mode("classification") # Use regression if predicting numbers

# Add recipe and tuning to workflow
rf_workflow = workflow() %>%
  add_recipe(rec) %>%
  add_model(rf_spec)

# Make tuning grid
rf_grid = grid_regular(
  trees(range = c(100,500)),
  mtry(range = c(1,12)),
  min_n(range = c(1,8)),
  levels = 3
)
# Set metrics to tune on
my_metrics = metric_set(accuracy, roc_auc)

# Tune up
rf_tuned = tune_grid(
  rf_workflow,
  resamples = cv_folds,
  grid = rf_grid,
  metrics = my_metrics
)

# Show grid metrics
autoplot(rf_tuned)
show_best(rf_tuned, metric = "roc_auc")
best_rf = select_best(rf_tuned,metric = "roc_auc")

# Finalize workflow
final_rf_workflow = finalize_workflow(rf_workflow,best_rf)
final_rf_fit = last_fit(final_rf_workflow,split = split)

# Evaluating final model
collect_metrics(final_rf_fit)

# Generate predictions
preds_rf = collect_predictions(final_rf_fit)

# Variable importance for random forest. See FM type making its way into
# importance which makes sense given all FM types were approved
final_rf_fit %>% extract_fit_parsnip() %>% vip() + labs(title = "Random Forest Variable Importance")

cm_rf <- confusionMatrix(preds_rf$.pred_class, preds_rf$Denied, positive = "1")
cat("Random Forest Confusion Matrix:", "\n")
print(cm_rf$table)

# Random Forest Evaluation Metrics
accuracy_rf = cm_rf$overall["Accuracy"]
sensitivity_rf = cm_rf$byClass["Sensitivity"]
specificity_rf = cm_rf$byClass["Specificity"]

cat("Random Forest Accuracy:", accuracy_rf, "\n")
cat("Random Forest Sensitivity:", sensitivity_rf, "\n")
cat("Random Forest Specificity:", specificity_rf, "\n")

# Maybe need to consider switching out the state and just use the region due to
# how many one-hot-encoded variables it introduces
# Update: Tried it and actually makes the predictions very slightly worse

#################### KNN ####################

# Define KNN model specifications
# neighbors = tune() allows cross-validation to determine the best # of neighbors (K)
# weight_func = "rectangular" gives each neighbor an equal vote
# dist_power = 2 uses Euclidean distance to calculate distances between observations
# set_engine("kknn") specifies the KNN implementation
# set_mode("classification") because predicting accepted vs. denied declarations
knn_spec = nearest_neighbor(
  neighbors = tune(),
  weight_func = "rectangular",
  dist_power = 2
) %>%
  set_engine("kknn") %>%
  set_mode("classification")

# Add recipe and model to workflow
knn_workflow = workflow() %>%
  add_recipe(rec) %>%
  add_model(knn_spec)

# Make tuning grid
# neighbors = Tests K values between 3 and 30
# levels = Creates 10 evenly spaced values within that range
knn_grid = grid_regular(
  neighbors(range = c(3, 30)),
  levels = 10
)

# Set metrics to tune on
knn_metrics = metric_set(accuracy, roc_auc)

# Tune KNN using cross-validation
knn_tuned = tune_grid(
  object = knn_workflow,
  resamples = cv_folds,
  grid = knn_grid,
  control = control_grid(save_pred = TRUE),
  metrics = knn_metrics
)

# Make sure the tuning ran properly
show_best(knn_tuned, metric = "roc_auc")

# Select the best k
best_knn = select_best(knn_tuned, metric = "roc_auc")

# Finalize workflow with best parameters
final_knn_workflow = finalize_workflow(
  knn_workflow,
  best_knn
)

# Fit workflow to training data and predict test data
final_knn_fit = last_fit(
  final_knn_workflow,
  split = split
)

# Evaluating final model
collect_metrics(final_knn_fit)

# Generate predictions
preds_knn = collect_predictions(final_knn_fit)

# Confusion matrix for KNN
cm_knn = confusionMatrix(
  preds_knn$.pred_class,
  preds_knn$Denied,
  positive = "1"
)

cat("KNN Confusion Matrix:", "\n")
print(cm_knn$table)

# KNN Evaluation Metrics
accuracy_knn = cm_knn$overall["Accuracy"]
sensitivity_knn = cm_knn$byClass["Sensitivity"]
specificity_knn = cm_knn$byClass["Specificity"]

cat("KNN Accuracy:", accuracy_knn, "\n")
cat("KNN Sensitivity:", sensitivity_knn, "\n")
cat("KNN Specificity:", specificity_knn, "\n")

##########

### All Models Performance ###

# Decision Tree Evaluation Metrics
accuracy_dt = cm_tree$overall["Accuracy"]
sensitivity_dt = cm_tree$byClass["Sensitivity"]
specificity_dt = cm_tree$byClass["Specificity"]

cat("Decision Tree Accuracy:", accuracy_dt, "\n")
cat("Decision Tree Sensitivity:", sensitivity_dt, "\n")
cat("Decision Tree Specificity:", specificity_dt, "\n")

# Random Forest Evaluation Metrics
accuracy_rf = cm_rf$overall["Accuracy"]
sensitivity_rf = cm_rf$byClass["Sensitivity"]
specificity_rf = cm_rf$byClass["Specificity"]

cat("Random Forest Accuracy:", accuracy_rf, "\n")
cat("Random Forest Sensitivity:", sensitivity_rf, "\n")
cat("Random Forest Specificity:", specificity_rf, "\n")

# KNN Evaluation Metrics
accuracy_knn = cm_knn$overall["Accuracy"]
sensitivity_knn = cm_knn$byClass["Sensitivity"]
specificity_knn = cm_knn$byClass["Specificity"]

cat("KNN Accuracy:", accuracy_knn, "\n")
cat("KNN Sensitivity:", sensitivity_knn, "\n")
cat("KNN Specificity:", specificity_knn, "\n")

# Class Balance for report
table(combined_squashed$Denied)
# Class Balance as percentages
prop.table(table(combined_squashed$Denied)) * 100

# Training class balance
prop.table(table(train_df$Denied)) * 100
# Testing class balance
prop.table(table(test_df$Denied)) * 100

##########

# Extended visualizations

# Sorting denial rate by incident type
combined_squashed %>%
  group_by(incidentType) %>%
  summarise(
    DenialRate = mean(as.numeric(as.character(Denied))) * 100,
    Count = n()
  ) %>%
  ggplot(aes(x = fct_reorder(incidentType, DenialRate),
             y = DenialRate)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Denial Rate by Disaster Type",
    x = "Disaster Type",
    y = "Denial Rate (%)"
  ) +
  theme_minimal()

# Print out the percentages and sample sizes associated
disaster_type_rates = combined_squashed %>%
  group_by(incidentType) %>%
  summarise(
    Total = n(),
    DeniedCount = sum(.data$Denied == "1"),
    ApprovedCount = sum(.data$Denied == "0"),
    DenialRate = round(mean(.data$Denied == "1") * 100, 2),
    ApprovalRate = round(mean(.data$Denied == "0") * 100, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DenialRate))

print(disaster_type_rates, n = Inf)

# (my personal preference)
# dev.cur()
# dev.off()