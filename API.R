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
#* @param category:factor Category of Video (one of fifteen) 
#* @param duration:numeric Duration of Video (in seconds)
#* @param title_length:numeric Length of Title (in characters)
#* @param thumbnail:binary Is a thumbnail present?
#* @param upload_time:factor Time of Day Video was Uploaded
#* @param upload_day:factor Day of Week Video was Uploaded
#* @param tags_count:numeric Number of Tags
#* @param description_length:numeric Length of Description (in characters)
#* @param subscriber_count:numeric Number of Subscribers
#* @param likes:numeric Number of Likes
#* @param comments:numeric Number of Comments
#* @param shares:numeric Number of Shares
#* @param viral:binary Did the video go viral?
#* @get /pred
#* @post /pred
function(category = "News",
         duration = round(mean(sqrt(viral_videos$duration_sec))),
         title_length = round(mean(viral_videos$title_length)),
         thumbnail = "0",
         upload_time = "Evening",
         upload_day = "Mon",
         tags_count = round(mean(sqrt(viral_videos$tags_count))),
         description_length = round(mean(sqrt(viral_videos$description_length))),
         subscriber_count = round(mean(log(viral_videos$subscriber_count))),
         likes = round(mean(log(viral_videos$likes))),
         comments = round(mean(log(viral_videos$comments+1))),
         shares = round(mean(log(viral_videos$shares))),
         viral = "0"){
  
  new_values <- data.frame(
    category = as.factor(category),
    duration = as.numeric(duration),
    title_length = as.numeric(title_length),
    thumbnail = as.factor(thumbnail),
    upload_time = as.factor(upload_time),
    upload_day = as.factor(upload_day),
    tags_count = as.numeric(tags_count),
    description_length = as.numeric(description_length),
    subscriber_count = as.numeric(subscriber_count),
    likes = as.numeric(likes),
    comments = as.numeric(comments),
    shares = as.numeric(shares),
    viral = as.factor(viral)
  )
  
  preds = predict(best_model,new_values)
  
  return(list(new_values,preds))
  
}

#* @get /info
function(){
  
  print("Cody Ashby")
  # url for rendered github pages site
  
}
