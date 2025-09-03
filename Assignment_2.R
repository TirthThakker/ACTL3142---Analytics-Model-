library("readxl")
library("dplyr")
library("stringr")
library("ggplot2")
library("jsonlite")
library("car")
library("rpart")
library("rpart.plot")
library("pROC")
library("randomForest")
library("writexl")
library("moments")
library("boot")


#Loading the data in to an excel file 
air_df<- read_excel("AirbnbMelbourneV2.xlsx")
#converting instant bookable, superhost to boolean
for (i in 1:nrow(air_df)) {
  if(air_df$instant_bookable[i] == "t"){
    air_df$instant_bookable[i] <- TRUE
  } else {
    air_df$instant_bookable[i] <- FALSE
  }
  if(is.na(air_df$host_is_superhost[i])){
    air_df$host_is_superhost[i] <- FALSE
  }
  else if(air_df$host_is_superhost[i]== "t"){
    air_df$host_is_superhost[i] <- TRUE
  }
  else{
    air_df$host_is_superhost[i] <- FALSE
  }
  
}

#converting variables to appropriate data types
air_df$instant_bookable <- as.logical(air_df$instant_bookable)
air_df$host_response_rate <- as.numeric(air_df$host_response_rate)
air_df$host_acceptance_rate <- as.numeric(air_df$host_acceptance_rate)
air_df$first_review <- as.Date(air_df$first_review, origin = "1970-01-01")

#Question 1 - Classification Tasks 
#creating High Average score and average score variables
air_df$HAS <- 0
air_df$avg_score <- 0
for (i in 1:nrow(air_df)){
  air_df$avg_score[i] <- sum(air_df$review_scores_value[i], air_df$review_scores_rating[i], air_df$review_scores_location[i], air_df$review_scores_communication[i], air_df$review_scores_cleanliness[i], air_df$review_scores_checkin[i], air_df$review_scores_accuracy[i])/7
  if (air_df$avg_score[i] > 4.9){
    air_df$HAS[i] <- 1
  }
}
boxplot(host_response_rate ~ HAS, data = air_df, ylim = c(0.9, 1))
#transforming respone rates
air_df$always_responds <- FALSE 
for (i in 1:nrow(air_df)) {
  if(air_df$host_response_rate[i] == 1){
    air_df$always_responds[i] <- TRUE
  }
}

#transforming verification lists
air_df<-air_df %>%
  mutate(
    host_verifications = gsub("'", '"', host_verifications),  # Replace single quotes for JSON parsing
    verifications_list = lapply(host_verifications, fromJSON)  # Parse JSON
  )
verif_table <- table(unlist(air_df$verifications_list))
verif_names <- names(verif_table)

for(i in 1:length(verif_names)){
  columnName <- paste0("verification_", verif_names[i])
  air_df[[columnName]] <- sapply(air_df$verifications_list, function(x) verif_names[i] %in% x)
}

#transforming amenity lists
air_df$amenity_list <- lapply(air_df$amenities, fromJSON)

amenity_freq <- table(unlist(air_df$amenity_list))
needed_amenities <- names(amenity_freq[amenity_freq > 0.05*nrow(air_df)])


for(i in 1:length(needed_amenities)){
  columnName <- gsub("[’' ]","_",needed_amenities[i])
  air_df[[columnName]] <- sapply(air_df$amenity_list, function(x) needed_amenities[i] %in% x)
}
#testing amenities
model_logical_amenities <- air_df %>%
  select(HAS, where(is.logical)) %>% select(-instant_bookable, -always_responds, -verification_email, -verification_phone, -verification_work_email)
#testing other logic vars 
model_logical_other <- air_df %>%
  select(HAS, instant_bookable, verification_email, verification_phone, verification_work_email, always_responds)

#chisq testing
p_values <- rep(0, ncol(model_logical_amenities)-1)
names(p_values)<- colnames(model_logical_amenities)[-1]

HAS <- model_logical_amenities$HAS

for (i in 2:ncol(model_logical_amenities)) {
    min_p <- 1
    test_var <- model_logical_amenities[[i]]
    for (level in unique(test_var)) {
      successes <- sum(HAS[test_var == level])
      total <- length(HAS[test_var == level])
      test <- prop.test(successes, total, p = mean(HAS))

      if(test$p.value < min_p){
        min_p <- test$p.value
      }
      
    }
    p_values[i-1] <- min_p
}
top_vars <- sort(p_values)[1:20]
sig_amenities <- names(top_vars)
print(sig_amenities)

sig_variables <- rep("", ncol(model_logical_other))
j<-0
for (i in 2:ncol(model_logical_other)) {
  test_var <- model_logical_other[[i]]
  for (level in unique(test_var)) {
    successes <- sum(HAS[test_var == level])
    total <- length(HAS[test_var == level])
    test <- prop.test(successes, total, p = mean(HAS))
    
    if(test$p.value < 0.05){
      j <- j+1
      sig_variables[j] <- colnames(model_logical_other)[[i]]
      break
    }
    
  }
}
sig_variables <- sig_variables[1:j]
print(sig_variables)

amenity_names <- gsub("[’' ]","_",needed_amenities)
#tree for amenities
tree_model_amenities <- air_df %>%
  select(all_of(amenity_names))
  
#trying to find amenities that have the highest impact on HAS
amenities_tree <- rpart(HAS ~ ., data = tree_model_amenities, method = "class", control = c(cp = 0.01))
rpart.plot(amenities_tree,
           type = 3,
           fallen.leaves = TRUE, 
           compress = TRUE,
           tweak = 1)
#tree for host
tree_model_hostChar <- air_df %>%
  select(HAS, host_response_time, host_acceptance_rate, host_is_superhost, host_total_listings_count, host_has_profile_pic, host_identity_verified, verification_work_email, always_responds, Host_greets_you)

host_tree <- rpart(HAS~., data = tree_model_hostChar, method = "class", control = c(cp = 0.01))
rpart.plot(host_tree,
           type = 3,
           fallen.leaves = TRUE,
           compress = TRUE,
           tweak = 1)

air_df$cost_pp <- air_df$price/air_df$accommodates
#tree for everything else
tree_model_general <- air_df %>%
  select(HAS, cost_pp,bathrooms, availability_30, availability_60, availability_90, availability_365,maximum_nights, maximum_maximum_nights, maximum_minimum_nights, minimum_nights, minimum_minimum_nights, minimum_maximum_nights, minimum_nights_avg_ntm, maximum_nights_avg_ntm, has_availability, instant_bookable)


general_tree <- rpart(HAS~., data = tree_model_general, method = "class", control = c(cp = 0.008))
rpart.plot(general_tree,
           type = 3,           
           faclen = 2,
           tweak = 0.95,
           compress = TRUE,
           fallen.leaves = TRUE, 
           clip.right.labs = FALSE)


final_step_subset <- air_df %>%
  select(HAS, maximum_nights, cost_pp, host_total_listings_count, host_is_superhost, sig_amenities, sig_variables, Pets_allowed)


#stepwise
final_step_subset$maximum_nights <- scale(final_step_subset$maximum_nights)
final_step_subset$cost_pp <- scale(final_step_subset$cost_pp)
final_step_subset$host_total_listings_count <- scale(final_step_subset$host_total_listings_count)

set.seed(5)
test_index <- sample(1:nrow(final_step_subset), 0.2*nrow(final_step_subset))
class_test <- final_step_subset[test_index,]
final_step_subset_train <- final_step_subset[-test_index,]

has_model <- glm(HAS ~ ., family = binomial, data = final_step_subset_train)
stepwise_classification <- step(has_model, HAS ~ ., direction = "backward", trace = 0, k = log(nrow(final_step_subset_train)))
print(summary(stepwise_classification))
print(anova(stepwise_classification))

final_step_subset_train$inst_gym <- interaction(final_step_subset_train$instant_bookable, final_step_subset_train$Gym)
final_step_subset_train$outdoor_furn_pets <- interaction(final_step_subset_train$Outdoor_furniture, final_step_subset_train$Pets_allowed)
class_test$inst_gym <- interaction(class_test$instant_bookable, class_test$Gym)
class_test$outdoor_furn_pets <- interaction(class_test$Outdoor_furniture, class_test$Pets_allowed)


#add interactions
model_class<-glm(formula = HAS ~ maximum_nights + cost_pp + host_total_listings_count + 
                   host_is_superhost + Books_and_reading_material + Outdoor_dining_area + 
                   Blender + Host_greets_you + Breakfast + `Coffee_maker:_Nespresso` + 
                   verification_work_email + always_responds + inst_gym + outdoor_furn_pets, family = binomial, 
                 data = final_step_subset_train)


print(summary(model_class))
print(anova(model_class))
print(vif(model_class))
#finall model
model_class_2 <- glm(formula = HAS ~ maximum_nights + cost_pp + host_total_listings_count + 
                       host_is_superhost + Books_and_reading_material + Outdoor_dining_area + 
                       Blender + Host_greets_you + Breakfast + `Coffee_maker:_Nespresso` + 
                       verification_work_email + always_responds + inst_gym, family = binomial, 
                     data = final_step_subset_train)
print(summary(model_class_2))
print(anova(model_class_2))
print(vif(model_class_2))


#cross validation
class_cost <- function(obs,pred){
  mean((pred>0.5) != obs)
}

set.seed(17)
cv_step_model <- cv.glm(data = final_step_subset_train, glmfit = stepwise_classification, cost = class_cost, K = 10 )
cv_model_class_2 <- cv.glm(data = final_step_subset_train, glmfit = model_class_2, cost = class_cost, K = 10)

print(cv_step_model$delta[1])
print(cv_model_class_2$delta[1])
#Question 2 Diagnostics 
model_class_prob <- predict(model_class_2,newdata = final_step_subset_train, type = "response")
roc_plot <- roc(final_step_subset_train$HAS, model_class_prob, auc=TRUE)
plot(roc_plot)
cat("AUC:", auc(roc_plot), "\n")

model_class_pred <- rep(0, length(model_class_prob))
model_class_pred[model_class_prob > 0.5] = 1
conf_mat <- table(model_class_pred, final_step_subset_train$HAS)
cat("TPR",conf_mat[2,2]/sum(conf_mat[1,2], conf_mat[2,2]))
cat("FPR",conf_mat[2,1]/sum(conf_mat[1,1], conf_mat[2,1]))
print(conf_mat)

model_class_pred[model_class_prob > 0.35] = 1
conf_mat <- table(model_class_pred, final_step_subset_train$HAS)
cat("TPR",conf_mat[2,2]/sum(conf_mat[1,2], conf_mat[2,2]))
cat("FPR",conf_mat[2,1]/sum(conf_mat[1,1], conf_mat[2,1]))
print(conf_mat)

prob_test <- predict(model_class_2,newdata = class_test, type = "response")
test_pred <- rep(0, length(prob_test))
test_pred[prob_test > 0.35] = 1
err_rate_test <- sum(class_test$HAS != test_pred)/nrow(class_test)
conf_mat_test <- table(test_pred, class_test$HAS)
cat("TPR",conf_mat_test[2,2]/sum(conf_mat_test[1,2], conf_mat_test[2,2]))
cat("FPR",conf_mat_test[2,1]/sum(conf_mat_test[1,1], conf_mat_test[2,1]))
print(err_rate_test)
print(conf_mat_test)


#PART 2 
#Q1
hist_plot <- hist(air_df$price)
hist_plot_2 <- hist(log(air_df$price))
print(skewness(air_df$price))
print(kurtosis(air_df$price)-3)
print(skewness(log(air_df$price)))
print(kurtosis(log(air_df$price))-3)

#Applying all transformations to the test subset
test_subset <- read_excel("AirbnbMelbourneTest.xlsx")

for (i in 1:nrow(test_subset)) {
  if(test_subset$instant_bookable[i] == "t"){
    test_subset$instant_bookable[i] <- TRUE
  } else {
    test_subset$instant_bookable[i] <- FALSE
  }
  if(is.na(air_df$host_is_superhost[i])){
    test_subset$host_is_superhost[i] <- FALSE
  }
  else if(air_df$host_is_superhost[i]== "t"){
    test_subset$host_is_superhost[i] <- TRUE
  }
  else{
    test_subset$host_is_superhost[i] <- FALSE}
}

test_subset$instant_bookable <- as.logical(test_subset$instant_bookable)
test_subset$host_response_rate <- as.numeric(test_subset$host_response_rate)
test_subset$host_acceptance_rate <- as.numeric(test_subset$host_acceptance_rate)
test_subset$first_review <- as.Date(test_subset$first_review, origin = "1970-01-01")


test_subset<-test_subset %>%
  mutate(
    host_verifications = gsub("'", '"', host_verifications),  # Replace single quotes for JSON parsing
    verifications_list = lapply(host_verifications, fromJSON)  # Parse JSON
  )
verif_table <- table(unlist(test_subset$verifications_list))
verif_names <- names(verif_table)

for(i in 1:length(verif_names)){
  columnName <- paste0("verification_", verif_names[i])
  test_subset[[columnName]] <- sapply(test_subset$verifications_list, function(x) verif_names[i] %in% x)
}

test_subset$amenity_list <- lapply(test_subset$amenities, fromJSON)

for(i in 1:length(needed_amenities)){
  columnName <- gsub("[’' ]","_",needed_amenities[i])
  test_subset[[columnName]] <- sapply(test_subset$amenity_list, function(x) needed_amenities[i] %in% x)
}


amenity_names <- gsub("[’' ]","_",needed_amenities)
price_model_amenities <- air_df %>%
  select(all_of(amenity_names))
air_df_v2<- air_df %>%
  select(-colnames((price_model_amenities)))


price_model_amenities$price <- air_df_v2$price
price_cor<- cor(select(price_model_amenities, where(is.logical)),price_model_amenities$price)
model_amenities <- rownames(price_cor)[abs(price_cor[,1]) > 0.08]

amenities_subset <- price_model_amenities %>%
  select(price, model_amenities)
View(amenities_subset)
amenity_cor <- cor(amenities_subset)
View(amenity_cor)

for (i in 1:(nrow(amenity_cor)-1)) {
  for (j in (i+1):ncol(amenity_cor)) {
    if(abs(amenity_cor[i,j]) > 0.4){
      cat(colnames(amenity_cor)[j], "and", rownames(amenity_cor)[i],"\n")
    }
  }
}
#removing amenities that seem to related to others (in this case correlated to BBQ grill and free dryer)
amenities_subset_v2 <- amenities_subset %>% 
  select(-price,-Barbecue_utensils, -`Free_washer_–_In_unit`)
#removing unnecessary variables 
air_df_v3 <- air_df_v2 %>%
  select(-host_since, -host_response_time, -host_listings_count, -host_verifications, -host_has_profile_pic, -host_identity_verified, -latitude, -longitude, -property_type, -bathrooms_text, -amenities, -first_review, -last_review, -HAS,-avg_score, -always_responds, -cost_pp, -amenity_list, -verifications_list)

before_PCA <- cbind(air_df_v3, amenities_subset_v2)

names_df <- before_PCA %>%
  select(-price)

test_pre_PCA <- test_subset %>%
  select(colnames(names_df))

#PCA
people_data <- before_PCA %>%
  select(accommodates, bedrooms, beds)

availability_data <- before_PCA %>%
  select(availability_30, availability_60, availability_90, availability_365)

maximum_nights_data <- before_PCA %>%
  select(maximum_nights, maximum_maximum_nights, maximum_nights_avg_ntm, minimum_maximum_nights)

minimum_nights_data <- before_PCA %>%
  select(minimum_nights, minimum_minimum_nights, minimum_nights_avg_ntm, maximum_minimum_nights)

review_data <- before_PCA %>% 
  select(review_scores_rating, review_scores_accuracy, review_scores_cleanliness, review_scores_checkin, review_scores_communication, review_scores_location, review_scores_value)

num_reviews_data <- before_PCA %>%
  select(number_of_reviews, number_of_reviews_ltm, number_of_reviews_l30d)

before_PCA_culled <- before_PCA %>%
  select(-colnames(people_data), -colnames(availability_data), -colnames(maximum_nights_data), -colnames(minimum_nights_data), -colnames(review_data), -colnames(num_reviews_data))

pca_people <- prcomp(people_data,scale. = TRUE)
pca_people_var <- pca_people$sdev^2
pve_people <- pca_people_var/sum(pca_people_var)
par(mar = c(5.1, 4, 2, 1), mgp = c(1.5, 0.5, 0))  
plot(pve_people, type = "b", xlab = "PCs", ylab = "proportion of var", main = "Accomodates, beds, bedrooms")
training_people_pca <- predict(pca_people,newdata = people_data)[,1:2]
colnames(training_people_pca) <- paste0("PeoplePCA_", 1:ncol(training_people_pca))

pca_availability<- prcomp(availability_data, scale. = TRUE)
pca_availability_var <- pca_availability$sdev^2
pve_availability<- pca_availability_var/sum(pca_availability_var)
plot(pve_availability, type = "b", xlab = "PCs", ylab = "PVE", main = "scree plot - availability")
training_availability <- predict(pca_availability, newdata = availability_data)[,1:3]
colnames(training_availability) <- paste0("AvailPCA_", 1:ncol(training_availability))

pca_maximum <- prcomp(maximum_nights_data, scale. = TRUE)
pca_max_var <- pca_maximum$sdev^2
pve_max <- pca_max_var/sum(pca_max_var)
plot(pve_max, type = "b",  xlab = "PCs", ylab = "PVE", main = "scree plot - max nights") 
training_max <- predict(pca_maximum, newdata = maximum_nights_data)[,1:3]
colnames(training_max) <- paste0("MaxPCA_", 1:ncol(training_max))

pca_minimum <- prcomp(minimum_nights_data, scale. = TRUE)
pca_min_var <- pca_minimum$sdev^2
pve_min <- pca_min_var/sum(pca_min_var)
plot(pve_min, type = "b",  xlab = "PCs", ylab = "PVE", main = "scree plot - min nights") 
training_min <- predict(pca_minimum, newdata = minimum_nights_data)[,1:3]
colnames(training_min) <- paste0("MinPCA_", 1:ncol(training_min))

pca_rev_scores <- prcomp(review_data, scale. = TRUE)
pca_rev_scores_var <- pca_rev_scores$sdev^2
pve_rev_scores <- pca_rev_scores_var/sum(pca_rev_scores_var)
plot(pve_rev_scores, type = "b",  xlab = "PCs", ylab = "PVE", main = "scree plot - review scores") 
training_rev_scores <- predict(pca_rev_scores, newdata = review_data)[,1:2]
colnames(training_rev_scores) <- paste0("RevScoresPCA_", 1:ncol(training_rev_scores))

pca_num_rev <- prcomp(num_reviews_data, scale. = TRUE)
pca_num_var <- pca_num_rev$sdev^2
pve_num_rev <- pca_num_var/sum(pca_num_var)
plot(pve_num_rev, type = "b",  xlab = "PCs", ylab = "PVE", main = "scree plot - num_reviews") 
training_num_rev <- predict(pca_num_rev, newdata = num_reviews_data)[,1:2]
colnames(training_num_rev) <- paste0("NumPCA_", 1:ncol(training_num_rev))

after_PCA_train <- cbind(training_people_pca, training_availability, training_max, training_min, training_rev_scores, training_num_rev, before_PCA_culled)
#Applying PCA transformations to test subset
test_people_data <- test_pre_PCA %>%
  select(accommodates, bedrooms, beds)

test_availability_data <- test_pre_PCA %>%
  select(availability_30, availability_60, availability_90, availability_365)

test_maximum_nights_data <- test_pre_PCA %>%
  select(maximum_nights, maximum_maximum_nights, maximum_nights_avg_ntm, minimum_maximum_nights)

test_minimum_nights_data <- test_pre_PCA %>%
  select(minimum_nights, minimum_minimum_nights, minimum_nights_avg_ntm, maximum_minimum_nights)

test_review_data <- test_pre_PCA %>% 
  select(review_scores_rating, review_scores_accuracy, review_scores_cleanliness, review_scores_checkin, review_scores_communication, review_scores_location, review_scores_value)

test_num_reviews_data <- test_pre_PCA %>%
  select(number_of_reviews, number_of_reviews_ltm, number_of_reviews_l30d)

test_pre_PCA_culled <- test_pre_PCA %>%
  select(-colnames(people_data), -colnames(availability_data), -colnames(maximum_nights_data), -colnames(minimum_nights_data), -colnames(review_data), -colnames(num_reviews_data))

test_pca_people <- predict(pca_people, newdata = test_people_data)[,1:2]
colnames(test_pca_people) <- paste0("PeoplePCA_", 1:ncol(test_pca_people))

test_availability <- predict(pca_availability, newdata = test_availability_data)[,1:3]
colnames(test_availability) <- paste0("AvailPCA_", 1:ncol(test_availability))

test_max <- predict(pca_maximum, newdata = test_maximum_nights_data)[,1:3]
colnames(test_max) <- paste0("MaxPCA_", 1:ncol(test_max))

test_min <- predict(pca_minimum, newdata = test_minimum_nights_data)[,1:3]
colnames(test_min) <- paste0("MinPCA_", 1:ncol(test_min))

test_rev_scores <- predict(pca_rev_scores, newdata = test_review_data)[,1:2]
colnames(test_rev_scores) <- paste0("RevScoresPCA_", 1:ncol(test_rev_scores))

test_num_rev <- predict(pca_num_rev, newdata = test_num_reviews_data)[,1:2]
colnames(test_num_rev) <- paste0("NumPCA_", 1:ncol(test_num_rev))

after_PCA_test <- cbind(test_pca_people, test_availability, test_max, test_min, test_rev_scores, test_num_rev, test_pre_PCA_culled)

colnames(after_PCA_test) <- make.names(colnames(after_PCA_test))
colnames(after_PCA_train) <- make.names(colnames(after_PCA_train))

#first rf model
set.seed(5)
rf_model <- randomForest(log(price)~.,data = after_PCA_train, importance=TRUE, ntree = 300)
print(rf_model)
importance(rf_model)
plot(rf_model)


after_PCA_train_narrow <- after_PCA_train %>%
  select(-verification_phone, -Portable_heater, -has_availability, - Coffee_maker, -Oven, -Private_entrance)

#second rf model  
set.seed(5)
rf_model_2 <- randomForest(log(price)~.,data = after_PCA_train_narrow, importance=TRUE, ntree = 100)
plot(rf_model_2)
final_rmse_2 <- sqrt(tail(rf_model_2$mse,1))
print(final_rmse_2)
print(rf_model_2)
importance(rf_model_2)
rf_plot <- data.frame(
  training_predicted = rep(0, 8990),
  residuals = rep(0, 8990),
  log_res = rep(0,8990)
)
#Calculating and plotting residuals 
log_pred <- predict(rf_model_2, newdata = after_PCA_train_narrow)
rf_plot$training_predicted <- exp(log_pred)
rf_plot$residuals <- after_PCA_train_narrow$price - rf_plot$training_predicted
rf_plot$log_res <- log(after_PCA_train_narrow$price) - log_pred

log_mse <- mean(rf_plot$log_res^2)
train_mse <- mean(rf_plot$residuals^2)
train_rmse <- sqrt(train_mse)
print(train_mse)
print(train_rmse)
print(log_mse)



#plot
res_vs_fitted <- ggplot(data = rf_plot, aes(log(training_predicted), log_res ))+
  geom_point()+
  geom_smooth(color = "blue", method = "loess")+
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs Fitted Values",
       x = "Fitted Values (log(Predicted Price))",
       y = "Residuals") +
  theme_minimal()

print(res_vs_fitted)

#test predictions and writing to excel 
test_result_vector <- exp(predict(rf_model_2, newdata = after_PCA_test))

raw_test <- read_excel("AirbnbMelbourneTest.xlsx")
raw_test <- raw_test %>%  
  select(-`your zID goes here (e.g. z1234567)`)
raw_test$z5536592 <- test_result_vector
write_xlsx(raw_test, "AirbnbMelbourneTest(2).xlsx")


