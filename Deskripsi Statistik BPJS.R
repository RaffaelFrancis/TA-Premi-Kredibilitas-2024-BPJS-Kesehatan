library(dplyr)
library(ggplot2)

# Load data
data <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk_fkr.csv")
kepesertaan <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/kepesertaan.csv")

# Filter dan normalisasi segmen
data <- data %>%
  filter(!is.na(segmen))

data$segmen[data$segmen %in% c(2, 3)] <- 2
data$segmen[data$segmen %in% c(4, 5)] <- 3

# Then, assign new labels to all segment codes
data$segmen <- factor(data$segmen,
                      levels = c(1, 2, 3),
                      labels = c("PBI", "PPU", "Mandiri"))
unique(data$segmen)
data <- data %>% filter(!is.na(biaya) & biaya != 0)

# Calculate total claim amount by year
total_claim_by_year <- data %>%
  group_by(tahun, segmen) %>%
  summarise(total_biaya = sum(biaya), .groups = 'drop')

# View the result
print(total_claim_by_year)
