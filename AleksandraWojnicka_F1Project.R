library(tidyverse)

#Set path to the datset folder
data_path <- "~/Downloads/F1 datasets/"

#Import the CSV files
races <- read_csv(file.path(data_path, "races.csv"))
results <- read_csv(file.path(data_path, "results.csv"))
qualifying <- read_csv(file.path(data_path, "qualifying.csv"))
drivers <- read_csv(file.path(data_path, "drivers.csv"))
constructors <- read_csv(file.path(data_path, "constructors.csv"))

#Filter the datasets
f1_data <- results %>%
  left_join(races, by = "raceId") %>%
  left_join(drivers, by = "driverId") %>%
  left_join(constructors, by = "constructorId") %>%
  left_join(qualifying, by = c("raceId", "driverId"), suffix = c("_race", "_qual")) %>%
  filter(year >= 2014 & year <= 2024)

write_csv(f1_data, "f1_results_2014_2024_clean.csv")

# Replace with the actual path on your system
f1_data <- read_csv("~/Downloads/f1_results_2014_2024_clean.csv")

#See the structure and summary of the data
glimpse(f1_data)
head(f1_data)
colnames(f1_data)
summary(f1_data)

#Remove unnecessary columns
f1_clean <- f1_data %>%
  select(
    -resultId,
    -raceId,
    -driverId,
    -constructorId_race,
    -constructorId_qual,
    -qualifyId,
    -url,
    -url.x,
    -url.y,
    -constructorRef,
    -positionText,
    -positionOrder,
    -number.x,
    -number.y,
    -code,
    -driverRef,
    -nationality.y,
    -nationality.x,
    -number,
    -fp1_date,
    -fp1_time,
    -fp2_date,
    -fp2_time,
    -fp3_date,
    -fp3_time,
    -circuitId,
    -time.y,
    -quali_date,
    -sprint_date,
    -sprint_time,
    -quali_time,
    -time.x
  )

#Combine driver first and last names
f1_clean <- f1_clean %>%
  mutate(driver_name = paste(forename, surname)) %>%
  select(-forename, -surname)

#Convert \N to NA
f1_clean <- f1_clean %>%
  mutate(across(where(is.character), ~na_if(.x, "\\N")))

#Convert columns to numeric
f1_clean <- f1_clean %>%
  mutate(
    position_race = as.numeric(position_race),
    fastestLap = as.numeric(fastestLap),
    fastestLapSpeed = as.numeric(fastestLapSpeed),
    milliseconds = as.numeric(milliseconds)
  )

#Convert fastestLapTime to numeric seconds
convert_time <- function(x) {
  if (is.na(x)) return(NA_real_)
  parts <- strsplit(x, ":")[[1]]
  as.numeric(parts[1]) * 60 + as.numeric(parts[2])
}

f1_clean <- f1_clean %>%
  mutate(fastestLapTime_sec = map_dbl(fastestLapTime, convert_time))

f1_clean <- f1_clean %>% select(-fastestLapTime)

#Convert q1, q2, and q3 to numeric seconds
convert_time <- function(x) {
  if (is.na(x)) return(NA_real_)
  parts <- strsplit(x, ":")[[1]]
  as.numeric(parts[1]) * 60 + as.numeric(parts[2])
}

f1_clean <- f1_clean %>%
  mutate(
    q1_sec = map_dbl(q1, convert_time),
    q2_sec = map_dbl(q2, convert_time),
    q3_sec = map_dbl(q3, convert_time)
  )

f1_clean <- f1_clean %>% select(-q1, -q2, -q3)

#Rename columns
f1_clean <- f1_clean %>%
  rename(
    race = name.x,
    constructor = name.y
  )

#Create a column for finished race
f1_clean <- f1_clean %>%
  mutate(finished = statusId == 1)

#Create a column for DNF
f1_clean <- f1_clean %>%
  mutate(dnf = !(statusId %in% c(1, 2)))

#Save the new clean file
write_csv(f1_clean, "f1_2014_2024_clean_final.csv")
