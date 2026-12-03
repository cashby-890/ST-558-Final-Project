# Install if necessary
library(tidyverse)
library(tidymodels)
library(ranger)
library(plumber)

viral_videos = read.csv("C:/Users/cashb/OneDrive/Documents/ST-558-Final-Project/viral_videos.csv",header=TRUE)

viral_videos <- viral_videos |>
  mutate(log_views = log(views),
         upload_day = factor(upload_day,levels=c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")),
         upload_hour = factor(upload_hour,levels=C(0:23),
                              labels=c(rep("Overnight",6),rep("Morning",6),rep("Afternoon",6),rep("Evening",6))),
         viral = as.factor(viral),
         thumbnail_face = as.factor(thumbnail_face),
         category = as.factor(category)) |>
  select(-views)

set.seed(555)
viral_split = initial_split(viral_videos,prop=0.7)
viral_train = training(viral_split)
viral_test = testing(viral_split)
viral_folds = vfold_cv(viral_train,5)

complete_recipe <- recipe(log_views ~ ., data = viral_videos) |>
  update_role(video_id, new_role = "ID") |>
  step_log(subscriber_count, likes, shares) |>
  step_log(comments, offset = 1) |>
  step_sqrt(duration_sec, description_length, tags_count)

random_forest <- rand_forest(mtry = tune(),
                             min_n = 10) |>
  set_engine("ranger",importance = "permutation") |>
  set_mode("regression")

complete_random_forest <- workflow() |>
  add_recipe(complete_recipe) |>
  add_model(random_forest)

fitted_complete_random_forest <- complete_random_forest |>
  tune_grid(resamples = viral_folds,
            grid = 5,
            metrics = metric_set(rmse))

best_ranfor_params <- select_best(fitted_complete_random_forest, metric = "rmse")

best_ranfor_workflow <- complete_random_forest |>
  finalize_workflow(best_ranfor_params)

fitted_best_ranfor <- best_ranfor_workflow |>
  last_fit(viral_split,metrics = metric_set(rmse))

fitted_best_ranfor |> collect_metrics()

best_model <- best_ranfor_workflow |>
  fit(viral_videos)

#* apiTitle Random Forest Predictions
#* apiDescription Based on a synthetic data set of 12,000 hypothetical YouTube videos
#* 
#* Unless otherwise specified, the default value for all numeric variables will be the rounded average of the raw values. 
#* Likewise, the most prevalent category will serve as the default for all categorical variables.
#* @param category:character Category of Video (Beauty, Comedy, Cooking, DIY, Education, Finance, Fitness, Gaming, Music, News, Science, Sports, Tech, Travel, Vlog)
#* @param duration:numeric Duration of Video (in seconds)
#* @param title_length:numeric Length of Title (in characters)
#* @param thumbnail:character Is a thumbnail present? (0 or 1)
#* @param upload_time:character Time of Day Video was Uploaded (Overnight, Morning, Afternoon, Evening)
#* @param upload_day:character Day of Week Video was Uploaded (Mon, Tue, Wed, Thu, Fri, Sat, Sun)
#* @param tags_count:numeric Number of Tags
#* @param description_length:numeric Length of Description (in characters)
#* @param subscriber_count:numeric Number of Subscribers
#* @param likes:numeric Number of Likes
#* @param comments:numeric Number of Comments
#* @param shares:numeric Number of Shares
#* @param viral:character Did the video go viral? (0 or 1)
#* @get /pred
#* @post /pred
function(category = "News",
         duration = 632,
         title_length = 55,
         thumbnail = "0",
         upload_time = "Evening",
         upload_day = "Mon",
         tags_count = 15,
         description_length = 509,
         subscriber_count = 1009487,
         likes = 37506,
         comments = 4740,
         shares = 9503,
         viral = "0"){
  
  new_values <- data.frame(
    category = as.character(category),
    duration = as.numeric(duration),
    title_length = as.numeric(title_length),
    thumbnail = as.character(thumbnail),
    upload_time = as.character(upload_time),
    upload_day = as.character(upload_day),
    tags_count = as.numeric(tags_count),
    description_length = as.numeric(description_length),
    subscriber_count = as.numeric(subscriber_count),
    likes = as.numeric(likes),
    comments = as.numeric(comments),
    shares = as.numeric(shares),
    viral = as.character(viral)
  )
  
  preds = predict(best_model,new_values)
  
  return(list(new_values,preds))
  
}

#* 
#* @get /info
function(){
  
  name <- "Cody Ashby"
  github_page <- "https://cashby-890.github.io/ST-558-Final-Project/"
  
  paste0(name, github_page)
  
}
