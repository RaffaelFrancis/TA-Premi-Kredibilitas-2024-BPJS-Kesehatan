library(haven)
library(dplyr)
library(tidyr)


data = read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/merged_fkr.csv")


data <- data %>%
  filter(!is.na(segmen))




write.csv(mdata, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/mdata.csv", row.names = FALSE)




# First, recode segment 2 and 3 into a single category: 2 (PBI)
data$segmen[data$segmen %in% c(2, 3)] <- 2

# Then, assign new labels to all segment codes
data$segmen <- factor(ddata$segmen,
                       levels = c(1, 2, 4, 5),
                       labels = c("Bukan Pekerja", "PBI", "PBPU", "PPU"))



