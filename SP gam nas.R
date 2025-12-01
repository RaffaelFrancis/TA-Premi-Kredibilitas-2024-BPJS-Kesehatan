# =======================
# SEMI-PARAMETRIC BÜHLMANN-STRAUB (GAMMA)
# =======================

library(dplyr)
library(tidyr)
library(tibble)


# ----- 0) read & prepare data -----
data <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/nk_fkr.csv",
                 stringsAsFactors = FALSE)

data <- data %>%
  filter(!is.na(segmen)) %>%
  mutate(segmen = as.numeric(as.character(segmen)),
         segmen = case_when(
           segmen %in% c(2,3) ~ 2,
           segmen %in% c(4,5) ~ 3,
           TRUE ~ segmen
         ),
         segmen = factor(segmen, levels = c(1,2,3),
                         labels = c("Mandiri","PBI","PPU"))
  )

# total claim per peserta–tahun–segmen
summary_df <- data %>%
  group_by(tahun, segmen, id) %>%
  summarise(xi = sum(biaya, na.rm = TRUE), .groups = "drop")

# ensure all year×segment exist
years <- sort(unique(summary_df$tahun))
segments <- c("Mandiri","PBI","PPU")
keys <- expand.grid(tahun = years, segmen = segments, stringsAsFactors = FALSE)

list_df <- lapply(seq_len(nrow(keys)), function(i) {
  yr <- keys$tahun[i]; sg <- keys$segmen[i]
  df <- summary_df %>% filter(tahun == yr & as.character(segmen) == sg)
  if (nrow(df) == 0) tibble(id=character(), xi=numeric(), tahun=yr, segmen=sg)
  else df
})
names(list_df) <- paste0("df_", keys$tahun, "_", keys$segmen)

# ----- 1) exposures -----
exposure_nasional <- read.csv("C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/exposure_nasional.csv",
                              stringsAsFactors = FALSE)
exp_long <- exposure_nasional %>%
  pivot_longer(cols = starts_with("X"), names_to = "col", values_to = "exposure") %>%
  mutate(tahun = as.numeric(sub("^X","",col))) %>%
  select(segmen, tahun, exposure)

# ----- 2) info per df -----
df_info <- lapply(names(list_df), function(nm){
  df <- list_df[[nm]]
  yr <- if (nrow(df)>0) unique(df$tahun) else as.numeric(sub("df_(\\d+)_.*","\\1",nm))
  sg <- if (nrow(df)>0) unique(as.character(df$segmen)) else sub("df_\\d+_(.*)$","\\1",nm)
  n_claimers <- nrow(df)
  sum_xi <- if (n_claimers>0) sum(df$xi, na.rm=TRUE) else 0
  exp_row <- exp_long %>% filter(segmen==sg & tahun==yr)
  exposure_total <- if (nrow(exp_row)==1) exp_row$exposure else NA_real_
  zeros_count <- pmax(exposure_total - n_claimers, 0)
  list(name=nm, tahun=yr, segmen=sg, n_claimers=n_claimers,
       sum_xi=sum_xi, exposure=exposure_total, zeros=zeros_count, df=df)
})

info_tbl <- tibble(
  df_name = sapply(df_info, `[[`, "name"),
  tahun    = sapply(df_info, `[[`, "tahun"),
  segmen   = sapply(df_info, `[[`, "segmen"),
  n_claimers = sapply(df_info, `[[`, "n_claimers"),
  sum_xi   = sapply(df_info, `[[`, "sum_xi"),
  exposure = sapply(df_info, `[[`, "exposure"),
  zeros    = sapply(df_info, `[[`, "zeros"))

# ----- 3) global mean & variance -----
total_sum_xi <- sum(info_tbl$sum_xi, na.rm=TRUE)
total_exposure <- sum(info_tbl$exposure, na.rm=TRUE)
xbar_total <- total_sum_xi / total_exposure

ss_components <- sapply(df_info, function(entry){
  df <- entry$df
  ss_claimers <- if (nrow(df)>0) sum((df$xi - xbar_total)^2, na.rm=TRUE) else 0
  n_claimers <- nrow(df)
  N_total <- entry$exposure
  n_zeros <- N_total - n_claimers
  zeros_contrib <- n_zeros * (0 - xbar_total)^2
  ss_claimers + zeros_contrib
})
SS_total <- sum(ss_components, na.rm=TRUE)
S2_hat <- SS_total / (total_exposure - 1)

# ----- 4) fit Gamma GLM for α -----
# Use all individual-level severities (positive claims only)
indiv <- summary_df %>% filter(xi > 0)
mod <- glm(xi ~ 1, family = Gamma(link = "identity"), data = indiv)
phi_hat <- summary(mod)$dispersion
alpha_hat <- 1 / phi_hat
mu_hat <- mean(fitted(mod))

# ----- 5) Bühlmann–Straub Gamma estimates -----
a_hat <- (alpha_hat * S2_hat - xbar_total^2) / (1 + alpha_hat)
v_hat <- (S2_hat + xbar_total^2) / (1 + alpha_hat)

if (a_hat <= 0) {
  warning("a_hat <= 0; substituting small epsilon for stability.")
  a_for_z <- 1e-8
} else a_for_z <- a_hat

# ----- 6) credibility factor per segment -----
exp_2023 <- exp_long %>% filter(tahun == 2023) %>% select(segmen, exposure)
z_tbl <- exp_2023 %>%
  mutate(v = v_hat,
         a = a_hat,
         n_i = exposure,
         z = n_i / (n_i + (v / a_for_z)),
         note = ifelse(a_hat <= 0, "a_hat<=0; used epsilon", NA_character_))

# ----- 7) output -----
cat("=== Gamma Bühlmann–Straub Summary ===\n")
cat("alpha_hat:", alpha_hat, "\n")
cat("Total exposure:", total_exposure, "\n")
cat("xbar_total:", xbar_total, "\n")
cat("S2_hat:", S2_hat, "\n")
cat("a_hat:", a_hat, "\n")
cat("v_hat:", v_hat, "\n\n")
cat("z per segment (using exposure 2023):\n")
print(z_tbl)

# optional per-group SS
info_tbl2 <- info_tbl %>% mutate(ss_component = ss_components)
print(info_tbl2)


write.csv(z_tbl, "C:/Users/raffa/Desktop/My files/UPH/9) Semester Aksel 3/TA1/Clean data/semigam_nas.csv", row.names = FALSE)
