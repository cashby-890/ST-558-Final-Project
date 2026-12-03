#Install if necessary
library(plumber)

r <- plumb("C:\Users\cashb\OneDrive\Documents\ST-558-Final-Project\modeling_API.R")

r$run(port=8000)