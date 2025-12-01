library(haven)
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)

#2021
k2021 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2021/Data Sampel Final 2022/Reguler/202102_fktpkapitasi.dta")
nk2021 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2021/Data Sampel Final 2022/Reguler/202104_nonkapitasi.dta")
fkr2021 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2021/Data Sampel Final 2022/Reguler/202103_fkrtl.dta")
kepesertaan2021 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2021/Data Sampel Final 2022/Reguler/2015202101_kepesertaan.dta")



#2022
k2022 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2022/Data Sampel Tahun 2023/Reguler/202202_fktpkapitasi.dta")
nk2022 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2022/Data Sampel Tahun 2023/Reguler/202204_nonkapitasi.dta")
fkr2022 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2022/Data Sampel Tahun 2023/Reguler/202203_fkrtl.dta")
kepesertaan2022 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2015-2022/Data Sampel Tahun 2023/Reguler/2015202201_kepesertaan.dta")



#2023
k2023 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2023/Data Sampel 2015-2023/Data Sampel Reguler Edisi 2024/data/202302_fktpkapitasi.dta")
nk2023 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2023/Data Sampel 2015-2023/Data Sampel Reguler Edisi 2024/data/202304_nonkapitasi.dta")
fkr2023 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2023/Data Sampel 2015-2023/Data Sampel Reguler Edisi 2024/data/202303_fkrtl.dta")
kepesertaan2023 = read_dta("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Data Sampel/Data Sampel 2023/Data Sampel 2015-2023/Data Sampel Reguler Edisi 2024/data/2015202301_kepesertaan.dta")






# Kapitasi
k <- bind_rows(k2021, k2022, k2023)
vars_to_keep1 <- c("PSTV01", "FKP03", "FKP05", "FKP12")
k <- k %>% select(all_of(vars_to_keep1))
colnames(k) <- c("id", "tanggal", "prov", "segmen", "biaya")
k$tanggal <- as.Date(k$tanggal, format = "%Y-%m-%d")
k$tahun <- format(k$tanggal, "%Y")
k2123 <- k %>% filter(tahun %in% c("2021", "2022", "2023"))
unique(k$tahun)

write.csv(k2123, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/k2123.csv", row.names = FALSE)



#Non kapitasi
vars_to_keep2 <- c("PSTV01", "PNK03", "PNK06", "PNK12", "PNK18")
nk2021 <- nk2021 %>% select(all_of(vars_to_keep2))
nk2022 <- nk2022 %>% select(all_of(vars_to_keep2))
nk2023 <- nk2023 %>% select(all_of(vars_to_keep2))
nk <- bind_rows(nk2021, nk2022, nk2023)
colnames(nk) <- c("id", "tanggal", "prov", "segmen", "biaya")
nk$tanggal <- as.Date(nk$tanggal, format = "%Y-%m-%d")
nk$tahun <- format(nk$tanggal, "%Y")
nk2123 <- nk %>% filter(tahun %in% c("2021", "2022", "2023"))
unique(nk2123$tahun)

write.csv(nk2123, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk2123.csv", row.names = FALSE)



#FKRTL
fkr <- bind_rows(fkr2021, fkr2022, fkr2023)
vars_to_keep3 <- c("PSTV01", "FKL03", "FKL05", "FKL12", "FKL32")
fkr <- fkr %>% select(all_of(vars_to_keep3))
colnames(fkr) <- c("id", "tanggal", "prov", "segmen", "biaya")
fkr$tanggal <- as.Date(fkr$tanggal, format = "%Y-%m-%d")
fkr$tahun <- format(fkr$tanggal, "%Y")
fkr2123 <- fkr %>% filter(tahun %in% c("2021", "2022", "2023"))
unique(fkr2123$tahun)

write.csv(fkr2123, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/fkr2123.csv", row.names = FALSE)



#Kepesertaan
kepesertaan <- bind_rows(kepesertaan2021, kepesertaan2022, kepesertaan2023)
#data frame baru
kepesertaan2021aktif= kepesertaan2021[kepesertaan2021$PSTV17==1,]
kepesertaan2022aktif= kepesertaan2022[kepesertaan2022$PSTV17==1,]
kepesertaan2023aktif= kepesertaan2023[kepesertaan2023$PSTV17==1,]
# Example: combine 3 years into one dataset with "year" column
kepesertaan2021aktif$year <- 2021
kepesertaan2022aktif$year <- 2022
kepesertaan2023aktif$year <- 2023

kepesertaan <- bind_rows(
  kepesertaan2021aktif,
  kepesertaan2022aktif,
  kepesertaan2023aktif
)

# Map PSTV08 into 3 groups
segmen_map <- c(
  "1" = "PBI",   # PBI APBN
  "2" = "PBI",   # PBI APBD
  "3" = "PPU",   # PPU
  "4" = "Mandiri", # PBPU
  "5" = "Mandiri"  # Bukan Pekerja
)



distinct_id_count <- kepesertaan2023aktif %>%
  group_by(PSTV08) %>%
  summarise(distinct_pstv01_count = n_distinct(PSTV01))

# View the result
print(distinct_count_by_pstv08)

unique(kepesertaan$PSTV18)
write.csv(kepesertaan, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/kepesertaan.csv", row.names = FALSE)





#Gabung FKTP nk dan FKRTL
nk = read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk2123.csv")
fkr = read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/fkr2123.csv")
nk_fkr <- bind_rows(nk, fkr)
write.csv(nk_fkr, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk_fkr.csv", row.names = FALSE)






###################
# Create frequency table for PSTV08
pstv08_table <- kepesertaan %>%
  count(PSTV08) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(PSTV08)  # Arrange by the values 1-5

# View the table
print(pstv08_table)
