# Process 12+ hyset data to get maximum no. of time and catchments.

library(tidyverse)
library(data.table)  # For faster CSV reading

file_dir <- "D:/OneDrive/Desktop/Caravan_2025/timeseries/"

folder <- c("camels", "camelsaus", "camelsbr", "camelscl", "camelsgb", "lamah", "hysets")
xx = 7
file_names <- list.files(path = paste0(file_dir, folder[xx]),
                         pattern = "\\.csv$",
                         full.names = TRUE,
                         ignore.case = TRUE)

catchment <- gsub(pattern = "D:/OneDrive/Desktop/Caravan_2025/timeseries/hysets/hysets_", replacement = "", file_names)

catchment <- gsub(pattern = ".csv", replacement = "", catchment)

Val_Dates <- matrix(nrow = length(file_names), ncol = 6)
colnames(Val_Dates) <- c("catchment", "st_date", "en_date", "act_len", "seq_len", "yr_num")

for (ii in seq_along(file_names)) {
  temp <- fread(file_names[ii], select = c("date", "streamflow"))
  date <- temp$date
  data <- temp$streamflow
  rng <- range(date[!is.na(data)])
  act_cnt <- length(date[!is.na(data)])
  rng_len <- length(seq(as.Date(rng[1]), as.Date(rng[2]), by = "day"))
  Val_Dates[ii, 1] <- catchment[ii]
  Val_Dates[ii, 2:3] <- as.character(rng)
  Val_Dates[ii, 4] <- act_cnt
  Val_Dates[ii, 5] <- rng_len
  Val_Dates[ii, 6] <- sum(table(year(seq(as.Date(rng[1]), as.Date(rng[2]), by = "day"))) > 364)

  if (ii %% 500 == 0) { cat("Processed", ii, "iterations\n") }
}


View(Val_Dates)
write.csv(Val_Dates, file = paste0(folder[xx], "_streamflow_summary.csv")) # hysets_streamflow_summary.csv


## Process the `hysets.csv` to get the catchments =============================
cat_data <- read_csv("./01_analysis/hysets_streamflow_summary.csv")

st_len <- (cat_data$st_date == "1981-01-01") & (cat_data$yr_num >=30) & (cat_data$act_len == cat_data$seq_len)

cat_name <- cat_data$catchment[st_len]

attr_area <- read_csv("./01_analysis/HYSETS_Attributes_Caravan.csv")
gauge_ar <- gsub("hysets_", "", attr_area$gauge_id)

area_sel <- attr_area$area[gauge_ar %in% cat_name]

## Read the file of `cat_name`
file_dir <- "D:/OneDrive/Desktop/Caravan_2025/timeseries/hysets/"
dates <- seq(as.Date("1981-01-01"), as.Date("2011-12-31"), by = "day")
Q_data <- matrix(nrow = length(date), ncol = length(cat_name))
colnames(Q_data) <- cat_name

for (ii in seq_along(cat_name)) {
  fname <- paste0(file_dir, "hysets_", cat_name[ii], ".csv")
  temp <- fread(fname, select = c("date", "streamflow"))
  st <- which(temp$date == "1981-01-01")
  en <- which(temp$date == "2011-12-31")
  Q_data[, ii] <- temp$streamflow[st:en]
  rm(temp, st, en, fname)

  if (ii %% 500 == 0) { cat("Processed", ii, "iterations\n") }

}

Q_list <- list(Q = Q_data, dates = dates, sel_cats = cat_name)

save(Q_list, file = "./01_analysis/hyset_selected.RData")
