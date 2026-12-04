# Install if necessary
library(tidyverse)
library(tidymodels)
library(ranger)
library(plumber)

viral_videos = read.csv("C:/Users/cashb/OneDrive/Documents/ST-558-Final-Project/viral_videos.csv",header=TRUE)

viral_videos <- viral_videos |>
  mutate(across(where(is.integer),as.numeric),
         log_views = log(views),
         upload_day = factor(upload_day,levels=c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")),
         upload_hour = factor(upload_hour,levels=C(0:23),
                              labels=c(rep("Overnight",6),rep("Morning",6),rep("Afternoon",6),rep("Evening",6))),
         viral = as.factor(viral),
         thumbnail_face = as.factor(thumbnail_face),
         category = as.factor(category)) |>
  select(-c(views,video_id))

set.seed(555)
viral_split = initial_split(viral_videos,prop=0.7)
viral_train = training(viral_split)
viral_test = testing(viral_split)
viral_folds = vfold_cv(viral_train,5)

complete_recipe <- recipe(log_views ~ ., data = viral_videos) |>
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

#* Random Forest Predictions
#* Based on a synthetic data set of 12,000 hypothetical YouTube videos
#* Unless otherwise specified, the default value for all numeric variables will be the rounded average of the raw values. 
#* Likewise, the most prevalent category will serve as the default for all categorical variables.
#* @param category:character Category of Video (Beauty, Comedy, Cooking, DIY, Education, Finance, Fitness, Gaming, Music, News, Science, Sports, Tech, Travel, Vlog)
#* @param duration_sec:double Duration of Video (in seconds)
#* @param title_length:double Length of Title (in characters)
#* @param thumbnail_face:character Is a thumbnail present? (0 or 1)
#* @param upload_hour:character Time of Day Video was Uploaded (Overnight, Morning, Afternoon, Evening)
#* @param upload_day:character Day of Week Video was Uploaded (Mon, Tue, Wed, Thu, Fri, Sat, Sun)
#* @param tags_count:double Number of Tags
#* @param description_length:double Length of Description (in characters)
#* @param subscriber_count:double Number of Subscribers
#* @param likes:double Number of Likes
#* @param comments:double Number of Comments
#* @param shares:double Number of Shares
#* @param viral:character Did the video go viral? (0 or 1)
#* @get /pred
function(category = "News",
         duration_sec = 632,
         title_length = 55,
         thumbnail_face = "0",
         upload_hour = "Evening",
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
    duration_sec = sqrt(as.double(duration_sec)),
    title_length = as.double(title_length),
    thumbnail_face = as.character(thumbnail_face),
    upload_hour = as.character(upload_hour),
    upload_day = as.character(upload_day),
    tags_count = sqrt(as.double(tags_count)),
    description_length = sqrt(as.double(description_length)),
    subscriber_count = log(as.double(subscriber_count)+1),
    likes = log(as.double(likes)),
    comments = log(as.double(comments)),
    shares = log(as.double(shares)),
    viral = as.character(viral)
  )
  
  preds = predict(best_model,new_values)
  
  return(list(new_values,preds))
  
}

# Some sample URLs to try; here the localhost number is 127.0.0.1 and the port number is 43808
#http://127.0.0.1:43808/pred?category=News&duration_sec=632&title_length=55&thumbnail_face=0&upload_hour=Evening&upload_day=Mon&tags_count=15&description_length=509&subscriber_count=1009487&likes=37506&comments=4740&shares=9503&viral=0
#http://127.0.0.1:43808/pred?category=Gaming&duration_sec=812&title_length=46&thumbnail_face=1&upload_hour=Overnight&upload_day=Fri&tags_count=23&description_length=924&subscriber_count=742589&likes=18746&comments=2988&shares=6871&viral=0
#http://127.0.0.1:43808/pred?category=Music&duration_sec=300&title_length=46&thumbnail_face=1$upload_hour=Overnight&upload_day=Thu&tags_count=88&description_length=812&subscriber_count=468395&likes=58132&comments=3990&shares=11523&viral=0
#http://127.0.0.1:43808/pred?category=Comedy&duration_sec=2685&title_length=72&thumbnail_face=1&upload_hour=Afternoon&upload_day=Wed&tags_count=146&description_length=1626&subscriber_count=2483019&likes=33841&comments=4638&shares=9459&viral=1


#* 
#* @get /info
function(){
  
  name <- "Cody Ashby"
  github_page <- "https://cashby-890.github.io/ST-558-Final-Project/"
  
  list(paste0(name),
       paste0(github_page))
  
}

